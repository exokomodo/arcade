;; Accessibility and comfort settings, plus planet-size growth pacing.
(define-library (kaiju comfort)
  (export make-comfort comfort?
          comfort-shake-scale comfort-flash-scale comfort-turn-speed
          comfort-look-speed comfort-field-of-view comfort-sway comfort-invert-look? comfort-level-horizon? comfort-muted? comfort-subtitles?
          comfort-set-shake! comfort-set-flash! comfort-set-turn-speed!
          comfort-set-look-speed! comfort-set-field-of-view! comfort-set-sway!
          comfort-toggle-mute! comfort-toggle-subtitles! toggle-reduced-motion!
          comfort-sprint-toggle? comfort-breath-toggle?
          comfort-toggle-sprint! comfort-toggle-breath! comfort-toggle-invert-look! comfort-toggle-level-horizon! latch-step
          apply-shake apply-flash
          comfort->sexp sexp->comfort
         )
  (import (scheme base) (scheme inexact))
  (begin
    (define (clamp-or x lo hi fallback)
      (let ((v (inexact x)))
        (if (= v v) (max lo (min hi v)) fallback)))

    (define-record-type <comfort>
      (%make-comfort shake-scale flash-scale turn-speed look-speed field-of-view sway
                     muted? subtitles? reduced? saved-shake saved-flash
                     sprint-toggle? breath-toggle? invert-look? level-horizon?)
      comfort?
      (shake-scale comfort-shake-scale comfort-shake-scale-set!)
      (flash-scale comfort-flash-scale comfort-flash-scale-set!)
      (turn-speed comfort-turn-speed comfort-turn-speed-set!)
      (look-speed comfort-look-speed comfort-look-speed-set!) ; of the mouse
      (field-of-view comfort-field-of-view comfort-field-of-view-set!) ; degrees, top to bottom
      (sway comfort-sway comfort-sway-set!)
      (muted? comfort-muted? comfort-muted?-set!)
      (subtitles? comfort-subtitles? comfort-subtitles?-set!)
      (reduced? comfort-reduced? comfort-reduced?-set!)
      (saved-shake comfort-saved-shake comfort-saved-shake-set!)
      (saved-flash comfort-saved-flash comfort-saved-flash-set!)
      (sprint-toggle? comfort-sprint-toggle? comfort-sprint-toggle?-set!)
      (breath-toggle? comfort-breath-toggle? comfort-breath-toggle?-set!)
      (invert-look? comfort-invert-look? comfort-invert-look?-set!)
      (level-horizon? comfort-level-horizon? comfort-level-horizon?-set!)) ; in space, where nothing else is up

    (define (make-comfort)
      (%make-comfort 1.0 1.0 1.0 1.0 60.0 1.0 #f #f #f 1.0 1.0 #f #f #f #f))

    (define (comfort-set-shake! c v)
      (let ((clamped (clamp-or v 0.0 1.0 1.0)))
        (comfort-shake-scale-set! c clamped)
        (when (> clamped 0.0)
          (comfort-reduced?-set! c #f))
        clamped))

    (define (comfort-set-flash! c v)
      (let ((clamped (clamp-or v 0.0 1.0 1.0)))
        (comfort-flash-scale-set! c clamped)
        (when (> clamped 0.0)
          (comfort-reduced?-set! c #f))
        clamped))

    (define (comfort-set-turn-speed! c v)
      (let ((clamped (clamp-or v 0.4 2.0 1.0)))
        (comfort-turn-speed-set! c clamped)
        clamped))

    (define (comfort-set-look-speed! c v)
      (let ((clamped (clamp-or v 0.2 3.0 1.0)))
        (comfort-look-speed-set! c clamped)
        clamped))

    (define (comfort-set-field-of-view! c deg)
      (let ((clamped (clamp-or deg 45.0 90.0 60.0)))
        (comfort-field-of-view-set! c clamped)
        clamped))

    ;; How much the camera sways with each step.
    (define (comfort-set-sway! c v)
      (let ((clamped (clamp-or v 0.0 1.0 1.0)))
        (comfort-sway-set! c clamped)
        clamped))

    (define (comfort-toggle-mute! c)
      (let ((next (not (comfort-muted? c))))
        (comfort-muted?-set! c next)
        next))

    (define (comfort-toggle-subtitles! c)
      (let ((next (not (comfort-subtitles? c))))
        (comfort-subtitles?-set! c next)
        next))

    (define (comfort-toggle-sprint! c)
      (let ((next (not (comfort-sprint-toggle? c))))
        (comfort-sprint-toggle?-set! c next)
        next))

    (define (comfort-toggle-breath! c)
      (let ((next (not (comfort-breath-toggle? c))))
        (comfort-breath-toggle?-set! c next)
        next))

    (define (comfort-toggle-invert-look! c)
      (let ((next (not (comfort-invert-look? c))))
        (comfort-invert-look?-set! c next)
        next))

    (define (comfort-toggle-level-horizon! c)
      (let ((next (not (comfort-level-horizon? c))))
        (comfort-level-horizon?-set! c next)
        next))

    ;; Whether a toggled action is on after this frame. Each fresh press flips it; holding does nothing.
    (define (latch-step on? toggle? down? was-down?)
      (and toggle? (if (and down? (not was-down?)) (not on?) on?)))

    (define (toggle-reduced-motion! c)
      (let ((currently-reduced?
             (or (comfort-reduced? c)
                 (and (= (comfort-shake-scale c) 0.0)
                      (= (comfort-flash-scale c) 0.0)))))
        (if currently-reduced?
            (let ((restored-shake (if (> (comfort-saved-shake c) 0.0) (comfort-saved-shake c) 1.0))
                  (restored-flash (if (> (comfort-saved-flash c) 0.0) (comfort-saved-flash c) 1.0)))
              (comfort-shake-scale-set! c restored-shake)
              (comfort-flash-scale-set! c restored-flash)
              (comfort-reduced?-set! c #f)
              #f)
            (begin
              (comfort-saved-shake-set! c (if (> (comfort-shake-scale c) 0.0) (comfort-shake-scale c) 1.0))
              (comfort-saved-flash-set! c (if (> (comfort-flash-scale c) 0.0) (comfort-flash-scale c) 1.0))
              (comfort-shake-scale-set! c 0.0)
              (comfort-flash-scale-set! c 0.0)
              (comfort-reduced?-set! c #t)
              #t))))

    (define (apply-shake c amount)
      (let ((v (inexact amount)))
        (* (max 0.0 (if (= v v) v 0.0)) (comfort-shake-scale c))))

    (define (apply-flash c intensity)
      (let ((v (inexact intensity)))
        (* (max 0.0 (if (= v v) v 0.0)) (comfort-flash-scale c))))

    ;; The saved scales are what leaving reduced motion goes back to.
    (define (comfort->sexp c)
      (list (list 'shake (comfort-shake-scale c))
            (list 'flash (comfort-flash-scale c))
            (list 'turn-speed (comfort-turn-speed c))
            (list 'look-speed (comfort-look-speed c))
            (list 'field-of-view (comfort-field-of-view c))
            (list 'sway (comfort-sway c))
            (list 'invert-look? (comfort-invert-look? c))
            (list 'level-horizon? (comfort-level-horizon? c))
            (list 'muted? (comfort-muted? c))
            (list 'subtitles? (comfort-subtitles? c))
            (list 'reduced-motion (comfort-reduced? c))
            (list 'saved-shake (comfort-saved-shake c))
            (list 'saved-flash (comfort-saved-flash c))
            (list 'sprint-toggle? (comfort-sprint-toggle? c))
            (list 'breath-toggle? (comfort-breath-toggle? c))))

    ;; Builds new settings from untrusted data, or returns #f if any of it is invalid.
    (define (sexp->comfort sexp)
      (define (pairs? xs)
        (or (null? xs)
            (and (list? (car xs)) (= (length (car xs)) 2) (pairs? (cdr xs)))))
      (define (value key) (let ((e (assq key sexp))) (if e (cadr e) 'missing)))
      ;; Older saves lack the later settings.
      (define (value-or key default) (let ((v (value key))) (if (eq? v 'missing) default v)))
      (define (toggle key) (value-or key #f))
      (define (in-range? v lo hi) (and (real? v) (finite? v) (<= lo v hi)))
      (define (within? key lo hi) (in-range? (value key) lo hi))
      (and (list? sexp)
           (pairs? sexp)
           (within? 'shake 0.0 1.0) (within? 'flash 0.0 1.0)
           (within? 'saved-shake 0.0 1.0) (within? 'saved-flash 0.0 1.0)
           (within? 'turn-speed 0.4 2.0) (in-range? (value-or 'look-speed 1.0) 0.2 3.0)
           (in-range? (value-or 'field-of-view 60.0) 45.0 90.0) (in-range? (value-or 'sway 1.0) 0.0 1.0)
           (boolean? (toggle 'invert-look?)) (boolean? (toggle 'level-horizon?))
           (boolean? (value 'muted?)) (boolean? (value 'subtitles?)) (boolean? (value 'reduced-motion))
           (boolean? (toggle 'sprint-toggle?)) (boolean? (toggle 'breath-toggle?))
           (or (not (value 'reduced-motion)) (and (= (value 'shake) 0.0) (= (value 'flash) 0.0)))
           (%make-comfort (inexact (value 'shake)) (inexact (value 'flash))
                          (inexact (value 'turn-speed)) (inexact (value-or 'look-speed 1.0))
                          (inexact (value-or 'field-of-view 60.0)) (inexact (value-or 'sway 1.0))
                          (value 'muted?) (value 'subtitles?) (value 'reduced-motion)
                          (inexact (value 'saved-shake)) (inexact (value 'saved-flash))
                          (toggle 'sprint-toggle?) (toggle 'breath-toggle?) (toggle 'invert-look?) (toggle 'level-horizon?))))))
