(import (scheme base) (scheme inexact) (check) (kaiju comfort))

;; Predicate and defaults.
(define c (make-comfort))
(check-true "comfort? on record" (comfort? c))
(check-false "comfort? on number" (comfort? 42))
(check-false "comfort? on list" (comfort? '()))
(check-near "default shake-scale" 1.0 (comfort-shake-scale c))
(check-near "default flash-scale" 1.0 (comfort-flash-scale c))
(check-near "default turn-speed" 1.0 (comfort-turn-speed c))
(check-near "default camera-tilt" 30.0 (comfort-camera-tilt c))
(check-false "default muted?" (comfort-muted? c))
(check-false "default subtitles?" (comfort-subtitles? c))
(check-false "sprint is held by default" (comfort-sprint-toggle? c))
(check-false "breath is held by default" (comfort-breath-toggle? c))

;; Sprint and breath toggles flip independently and return the new state.
(let ((t (make-comfort)))
  (check-true "sprint toggle on" (comfort-toggle-sprint! t))
  (check-true "sprint toggle reads back" (comfort-sprint-toggle? t))
  (check-false "breath unaffected by sprint" (comfort-breath-toggle? t))
  (check-true "breath toggle on" (comfort-toggle-breath! t))
  (check-false "sprint toggle off" (comfort-toggle-sprint! t))
  (check-true "breath still on" (comfort-breath-toggle? t))
  (check-false "breath toggle off" (comfort-toggle-breath! t)))

;; The toggles are saved. Older saves lack them and mean hold.
(let ((t (make-comfort)))
  (comfort-toggle-sprint! t)
  (let* ((sexp (comfort->sexp t)) (back (sexp->comfort sexp)))
    (check-true "sprint toggle survives a save" (comfort-sprint-toggle? back))
    (check-false "breath toggle survives a save" (comfort-breath-toggle? back))
    (let ((old (sexp->comfort (let loop ((es sexp)) (cond ((null? es) '()) ((memq (caar es) '(sprint-toggle? breath-toggle?)) (loop (cdr es)))
                                                          (else (cons (car es) (loop (cdr es)))))))))
      (check-true "an older save loads" (comfort? old))
      (check-false "and holds to sprint" (comfort-sprint-toggle? old)))
    (check-false "a bad toggle is rejected" (sexp->comfort (cons '(sprint-toggle? 3) sexp)))))

;; latch-step: only a fresh press flips it, and only in toggle mode.
(check-true "press latches" (latch-step #f #t #t #f))
(check-true "holding keeps it" (latch-step #t #t #t #t))
(check-true "letting go keeps it" (latch-step #t #t #f #t))
(check-false "second press unlatches" (latch-step #t #t #t #f))
(check-false "holding doesn't relatch" (latch-step #f #t #t #t))
(check-false "hold mode never latches" (latch-step #f #f #t #f))
(check-false "hold mode clears a latch" (latch-step #t #f #f #f))

;; Independent instances.
(let ((other (make-comfort)))
  (comfort-set-shake! other 0.25)
  (comfort-toggle-mute! other)
  (check-near "other shake updated" 0.25 (comfort-shake-scale other))
  (check-near "original shake untouched" 1.0 (comfort-shake-scale c))
  (check-true "other muted" (comfort-muted? other))
  (check-false "original unmuted" (comfort-muted? c)))

;; Numeric setters: in-range, exact integers, boundaries, and clamping.
(check-near "set shake in range" 0.65 (comfort-set-shake! c 0.65))
(check-near "shake getter reflects setter" 0.65 (comfort-shake-scale c))
(check-near "set shake exact zero" 0.0 (comfort-set-shake! c 0))
(check-near "set shake exact one" 1.0 (comfort-set-shake! c 1))
(check-near "shake clamps low" 0.0 (comfort-set-shake! c -0.5))
(check-near "shake clamps high" 1.0 (comfort-set-shake! c 2.5))

(check-near "set flash in range" 0.4 (comfort-set-flash! c 0.4))
(check-near "flash getter reflects setter" 0.4 (comfort-flash-scale c))
(check-near "set flash exact zero" 0.0 (comfort-set-flash! c 0))
(check-near "set flash exact one" 1.0 (comfort-set-flash! c 1))
(check-near "flash clamps low" 0.0 (comfort-set-flash! c -1.0))
(check-near "flash clamps high" 1.0 (comfort-set-flash! c 1.75))

(check-near "set turn-speed in range" 1.35 (comfort-set-turn-speed! c 1.35))
(check-near "turn-speed getter reflects setter" 1.35 (comfort-turn-speed c))
(check-near "set turn-speed exact int" 2.0 (comfort-set-turn-speed! c 2))
(check-near "turn-speed low boundary" 0.4 (comfort-set-turn-speed! c 0.4))
(check-near "turn-speed clamps low" 0.4 (comfort-set-turn-speed! c 0.1))
(check-near "turn-speed clamps high" 2.0 (comfort-set-turn-speed! c 5.0))

(check-near "set tilt in range" 42.5 (comfort-set-tilt! c 42.5))
(check-near "tilt getter reflects setter" 42.5 (comfort-camera-tilt c))
(check-near "set tilt exact int" 35.0 (comfort-set-tilt! c 35))
(check-near "tilt low boundary" 20.0 (comfort-set-tilt! c 20.0))
(check-near "tilt high boundary" 50.0 (comfort-set-tilt! c 50.0))
(check-near "tilt clamps low" 20.0 (comfort-set-tilt! c 5.0))
(check-near "tilt clamps high" 50.0 (comfort-set-tilt! c 85.0))

;; Boolean toggles.
(check-true "mute toggles on" (comfort-toggle-mute! c))
(check-true "mute getter true" (comfort-muted? c))
(check-false "mute toggles off" (comfort-toggle-mute! c))
(check-false "mute getter false" (comfort-muted? c))

(check-true "subtitles toggle on" (comfort-toggle-subtitles! c))
(check-true "subtitles getter true" (comfort-subtitles? c))
(check-false "subtitles toggle off" (comfort-toggle-subtitles! c))
(check-false "subtitles getter false" (comfort-subtitles? c))

;; Reduced-motion toggle: from defaults.
(let ((rm (make-comfort)))
  (comfort-set-turn-speed! rm 1.5)
  (comfort-set-tilt! rm 38.0)
  (comfort-toggle-mute! rm)
  (comfort-toggle-subtitles! rm)
  (check-true "enable reduced motion" (toggle-reduced-motion! rm))
  (check-near "reduced shake zero" 0.0 (comfort-shake-scale rm))
  (check-near "reduced flash zero" 0.0 (comfort-flash-scale rm))
  (check-near "turn-speed unchanged by reduced motion" 1.5 (comfort-turn-speed rm))
  (check-near "tilt unchanged by reduced motion" 38.0 (comfort-camera-tilt rm))
  (check-true "mute unchanged by reduced motion" (comfort-muted? rm))
  (check-true "subtitles unchanged by reduced motion" (comfort-subtitles? rm))
  (check-false "disable reduced motion" (toggle-reduced-motion! rm))
  (check-near "restored default shake" 1.0 (comfort-shake-scale rm))
  (check-near "restored default flash" 1.0 (comfort-flash-scale rm)))

;; Reduced-motion toggle: custom saved values.
(let ((rm (make-comfort)))
  (comfort-set-shake! rm 0.7)
  (comfort-set-flash! rm 0.4)
  (check-true "enable reduced motion with custom scales" (toggle-reduced-motion! rm))
  (check-near "custom reduced shake zero" 0.0 (comfort-shake-scale rm))
  (check-near "custom reduced flash zero" 0.0 (comfort-flash-scale rm))
  (check-false "disable reduced motion restores custom" (toggle-reduced-motion! rm))
  (check-near "restored custom shake" 0.7 (comfort-shake-scale rm))
  (check-near "restored custom flash" 0.4 (comfort-flash-scale rm)))

;; Manual raise while reduced resets reduced state and saves new value on next toggle.
(let ((rm (make-comfort)))
  (check-true "reduced on" (toggle-reduced-motion! rm))
  (comfort-set-shake! rm 0.6)
  (check-true "next toggle reduces again" (toggle-reduced-motion! rm))
  (check-near "re-reduced shake zero" 0.0 (comfort-shake-scale rm))
  (check-near "re-reduced flash zero" 0.0 (comfort-flash-scale rm))
  (check-false "restore after manual raise" (toggle-reduced-motion! rm))
  (check-near "restores manually raised shake" 0.6 (comfort-shake-scale rm))
  (check-near "restores flash fallback 1.0" 1.0 (comfort-flash-scale rm)))

;; Both manually zeroed: toggle restores 1.0 / 1.0.
(let ((rm (make-comfort)))
  (comfort-set-shake! rm 0.0)
  (comfort-set-flash! rm 0.0)
  (check-false "manual zero toggles off reduced motion" (toggle-reduced-motion! rm))
  (check-near "manual zero restores shake 1.0" 1.0 (comfort-shake-scale rm))
  (check-near "manual zero restores flash 1.0" 1.0 (comfort-flash-scale rm)))

;; apply-shake and apply-flash scaling and non-negative clamping.
(let ((fx (make-comfort)))
  (check-near "default apply-shake passthrough" 0.8 (apply-shake fx 0.8))
  (check-near "default apply-flash passthrough" 0.5 (apply-flash fx 0.5))
  (check-near "apply-shake clamps negative" 0.0 (apply-shake fx -0.4))
  (check-near "apply-flash clamps negative" 0.0 (apply-flash fx -0.2))
  (check-near "apply-shake zero" 0.0 (apply-shake fx 0.0))
  (check-near "apply-flash zero" 0.0 (apply-flash fx 0.0))
  (comfort-set-shake! fx 0.5)
  (comfort-set-flash! fx 0.25)
  (check-near "scaled apply-shake" 0.4 (apply-shake fx 0.8))
  (check-near "scaled apply-flash" 0.15 (apply-flash fx 0.6))
  (toggle-reduced-motion! fx)
  (check-near "reduced apply-shake zero" 0.0 (apply-shake fx 1.0))
  (check-near "reduced apply-flash zero" 0.0 (apply-flash fx 1.0)))

;; planet-nutrition-scale targets, smoothness, monotonicity, and clamps.
(check-near "Home 2km exact float" 1.0 (planet-nutrition-scale 2000.0))
(check-near "Home 2km exact int" 1.0 (planet-nutrition-scale 2000))
(check-near "Moon 1km exact 1.15" 1.15 (planet-nutrition-scale 1000.0))
(check-true "Ember 4km near 0.82" (< (abs (- (planet-nutrition-scale 4000.0) 0.82)) 0.01))
(check-true "Frost 6km near 0.62" (< (abs (- (planet-nutrition-scale 6000.0) 0.62)) 0.01))

;; Smooth around Home (2 km).
(check-true "smooth just below 2km" (< (abs (- (planet-nutrition-scale 1999.0) 1.0)) 0.001))
(check-true "smooth just above 2km" (< (abs (- (planet-nutrition-scale 2001.0) 1.0)) 0.001))

;; Monotonic non-increasing across radii.
(let ((radii '(0.0 500.0 1000.0 1500.0 2000.0 3000.0 4000.0 5000.0 6000.0 8000.0 10000.0 20000.0)))
  (let loop ((rs radii))
    (when (and (pair? rs) (pair? (cdr rs)))
      (check-true "monotonic non-increasing"
                  (>= (planet-nutrition-scale (car rs))
                      (planet-nutrition-scale (cadr rs))))
      (loop (cdr rs)))))

;; Strictly decreasing through key planets.
(check-true "Moon > Home > Ember > Frost > 8km"
            (> (planet-nutrition-scale 1000.0)
               (planet-nutrition-scale 2000.0)
               (planet-nutrition-scale 4000.0)
               (planet-nutrition-scale 6000.0)
               (planet-nutrition-scale 8000.0)))

;; Extreme clamps.
(check-near "negative radius clamps high" 1.15 (planet-nutrition-scale -500.0))
(check-near "zero radius clamps high" 1.15 (planet-nutrition-scale 0.0))
(check-near "tiny radius clamps high" 1.15 (planet-nutrition-scale 500.0))
(check-near "10km clamps low" 0.45 (planet-nutrition-scale 10000.0))
(check-near "50km clamps low" 0.45 (planet-nutrition-scale 50000.0))

(check-done)
