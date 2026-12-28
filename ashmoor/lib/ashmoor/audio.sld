;; Procedural Lovecraftian audio cue catalog, note scaling, ambient drone
;; scheduler, and mixer targeting Komodo's km/play-tone note format:
;; #(freq-hz duration-sec wave volume).
(define-library (ashmoor audio)
  (export audio-cues audio-waves
          cue-notes
          note-freq note-duration note-wave note-volume
          scale-cue
          make-drone-scheduler drone-scheduler? drone-step!
          make-audio-mixer audio-mixer? mixer-muted? mixer-volume
          mixer-toggle-mute! mixer-set-volume! mixer-cue-notes)
  (import (scheme base) (scheme inexact))
  (begin
    (define audio-waves '(sine square saw triangle noise))

    (define min-freq 40.0)
    (define max-freq 2400.0)
    (define min-duration 0.01)
    (define max-duration 2.0)

    (define (clamp-range x lo hi)
      (cond ((or (not (real? x)) (nan? x)) lo)
            ((<= x lo) lo)
            ((>= x hi) hi)
            (else (inexact x))))

    (define (clamp-unit x)
      (cond ((or (not (real? x)) (nan? x)) 0.0)
            ((<= x 0.0) 0.0)
            ((>= x 1.0) 1.0)
            (else (inexact x))))

    (define (make-note freq dur wave vol)
      (vector (clamp-range freq min-freq max-freq)
              (clamp-range dur min-duration max-duration)
              wave
              (clamp-unit vol)))

    (define (note-freq n) (vector-ref n 0))
    (define (note-duration n) (vector-ref n 1))
    (define (note-wave n) (vector-ref n 2))
    (define (note-volume n) (vector-ref n 3))

    (define (copy-note n)
      (vector (note-freq n) (note-duration n) (note-wave n) (note-volume n)))

    (define (copy-notes ns)
      (map copy-note ns))

    ;; Deterministic procedural sound cues.
    ;; Frequencies in [40.0, 2400.0] Hz, durations in (0.0, 2.0] s,
    ;; volumes in [0.0, 1.0], waves in '(sine square saw triangle noise).
    (define cue-catalog
      (list
        (cons 'chop
              (list (make-note 310.0 0.055 'noise 0.32)
                    (make-note 185.0 0.085 'saw 0.36)
                    (make-note 110.0 0.095 'triangle 0.34)))
        (cons 'slash
              (list (make-note 640.0 0.050 'noise 0.30)
                    (make-note 415.0 0.065 'saw 0.30)
                    (make-note 247.0 0.075 'triangle 0.26)))
        (cons 'thrust
              (list (make-note 780.0 0.035 'noise 0.26)
                    (make-note 523.0 0.050 'triangle 0.32)
                    (make-note 330.0 0.055 'saw 0.24)))
        (cons 'hit
              (list (make-note 92.0 0.095 'sine 0.58)
                    (make-note 280.0 0.060 'noise 0.44)
                    (make-note 155.0 0.080 'saw 0.36)))
        (cons 'miss
              (list (make-note 520.0 0.045 'noise 0.18)
                    (make-note 290.0 0.065 'noise 0.12)))
        (cons 'dodge
              (list (make-note 440.0 0.060 'noise 0.24)
                    (make-note 660.0 0.050 'triangle 0.16)
                    (make-note 880.0 0.040 'triangle 0.12)))
        (cons 'block
              (list (make-note 622.0 0.055 'square 0.34)
                    (make-note 932.0 0.095 'triangle 0.28)
                    (make-note 440.0 0.045 'noise 0.26)
                    (make-note 311.0 0.110 'sine 0.22)))
        (cons 'stagger
              (list (make-note 196.0 0.080 'saw 0.44)
                    (make-note 138.6 0.120 'square 0.38)
                    (make-note 69.3 0.240 'sine 0.50)
                    (make-note 160.0 0.100 'noise 0.32)))
        (cons 'knockdown
              (list (make-note 120.0 0.090 'noise 0.46)
                    (make-note 82.4 0.140 'saw 0.42)
                    (make-note 51.9 0.300 'sine 0.56)))
        (cons 'maw-chomp
              (list (make-note 360.0 0.040 'noise 0.42)
                    (make-note 146.8 0.075 'saw 0.46)
                    (make-note 98.0 0.095 'saw 0.38)
                    (make-note 61.7 0.160 'sine 0.44)))
        (cons 'harvest
              (list (make-note 240.0 0.075 'noise 0.30)
                    (make-note 164.8 0.110 'saw 0.28)
                    (make-note 233.1 0.160 'triangle 0.30)
                    (make-note 329.6 0.220 'sine 0.26)))
        (cons 'graft
              (list (make-note 110.0 0.180 'sine 0.38)
                    (make-note 155.6 0.160 'triangle 0.30)
                    (make-note 220.0 0.190 'saw 0.24)
                    (make-note 261.6 0.240 'sine 0.26)))
        (cons 'cast
              (list (make-note 293.7 0.090 'triangle 0.30)
                    (make-note 349.2 0.110 'sine 0.32)
                    (make-note 440.0 0.130 'triangle 0.30)
                    (make-note 554.4 0.180 'sine 0.26)))
        (cons 'fizzle
              (list (make-note 311.1 0.065 'saw 0.26)
                    (make-note 207.7 0.095 'saw 0.22)
                    (make-note 123.5 0.140 'triangle 0.20)
                    (make-note 210.0 0.110 'noise 0.18)))
        (cons 'recall
              (list (make-note 220.0 0.120 'sine 0.28)
                    (make-note 329.6 0.130 'triangle 0.28)
                    (make-note 440.0 0.150 'sine 0.30)
                    (make-note 659.3 0.180 'triangle 0.26)
                    (make-note 880.0 0.260 'sine 0.22)))
        (cons 'icarian
              (list (make-note 220.0 0.080 'triangle 0.30)
                    (make-note 392.0 0.090 'triangle 0.32)
                    (make-note 698.5 0.110 'sine 0.32)
                    (make-note 1174.7 0.140 'triangle 0.30)
                    (make-note 1760.0 0.190 'sine 0.24)
                    (make-note 920.0 0.220 'noise 0.20)))
        (cons 'step-stone
              (list (make-note 420.0 0.032 'noise 0.18)
                    (make-note 118.0 0.045 'triangle 0.22)))
        (cons 'step-ash
              (list (make-note 720.0 0.055 'noise 0.15)
                    (make-note 380.0 0.065 'noise 0.12)
                    (make-note 86.0 0.040 'sine 0.14)))
        (cons 'crypt-drone
              (list (make-note 55.0 1.800 'sine 0.24)
                    (make-note 58.27 1.650 'triangle 0.16)
                    (make-note 77.78 1.500 'triangle 0.12)
                    (make-note 82.41 1.700 'sine 0.14)))))

    (define audio-cues (map car cue-catalog))

    (define (cue-notes cue)
      (let ((entry (assq cue cue-catalog)))
        (and entry (copy-notes (cdr entry)))))

    (define (scale-volume base mult)
      (cond ((or (not (real? base)) (nan? base)
                 (not (real? mult)) (nan? mult))
             0.0)
            ((or (<= base 0.0) (<= mult 0.0)) 0.0)
            ((infinite? mult) 1.0)
            (else (clamp-unit (* (inexact base) (inexact mult))))))

    (define (scale-cue notes volume-mult)
      (if (or (not notes) (null? notes))
          '()
          (map (lambda (n)
                 (vector (note-freq n)
                         (note-duration n)
                         (note-wave n)
                         (scale-volume (note-volume n) volume-mult)))
               notes)))

    ;; Ambient crypt drone scheduler.
    (define-record-type <drone-scheduler>
      (%make-drone-scheduler interval elapsed)
      drone-scheduler?
      (interval %drone-interval)
      (elapsed %drone-elapsed %drone-elapsed-set!))

    (define (make-drone-scheduler interval)
      (let ((safe-interval (if (and (real? interval) (finite? interval) (> interval 0.0))
                               (inexact interval)
                               1.0)))
        (%make-drone-scheduler safe-interval 0.0)))

    (define (drone-step! sched dt)
      (if (or (not (real? dt)) (not (finite? dt)) (<= dt 0.0))
          #f
          (let* ((interval (%drone-interval sched))
                 (eps (min 1e-9 (* 1e-6 interval)))
                 (next (+ (%drone-elapsed sched) (inexact dt))))
            (if (>= (+ next eps) interval)
                (let ((rem (- next (* interval (floor (/ (+ next eps) interval))))))
                  (%drone-elapsed-set! sched (if (< rem 0.0) 0.0 rem))
                  'crypt-drone)
                (begin
                  (%drone-elapsed-set! sched next)
                  #f)))))

    ;; Master mute and volume mixer.
    (define-record-type <audio-mixer>
      (%make-audio-mixer muted? volume)
      audio-mixer?
      (muted? mixer-muted? %mixer-muted-set!)
      (volume mixer-volume %mixer-volume-set!))

    (define (make-audio-mixer)
      (%make-audio-mixer #f 1.0))

    (define (mixer-toggle-mute! mixer)
      (let ((next (not (mixer-muted? mixer))))
        (%mixer-muted-set! mixer next)
        next))

    (define (mixer-set-volume! mixer vol)
      (let ((clamped (clamp-unit vol)))
        (%mixer-volume-set! mixer clamped)
        clamped))

    (define (mixer-cue-notes mixer cue)
      (if (mixer-muted? mixer)
          '()
          (let ((notes (cue-notes cue)))
            (if notes
                (scale-cue notes (mixer-volume mixer))
                '()))))))
