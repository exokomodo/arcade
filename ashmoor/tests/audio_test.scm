(import (scheme base) (scheme inexact) (check) (ashmoor audio))

(define (all? pred xs)
  (or (null? xs) (and (pred (car xs)) (all? pred (cdr xs)))))

(define (any? pred xs)
  (and (pair? xs) (or (pred (car xs)) (any? pred (cdr xs)))))

(define (unique-syms? xs)
  (let loop ((rest xs) (seen '()))
    (cond ((null? rest) #t)
          ((memq (car rest) seen) #f)
          (else (loop (cdr rest) (cons (car rest) seen))))))

(define (valid-note? n)
  (and (vector? n)
       (= (vector-length n) 4)
       (let ((f (note-freq n))
             (d (note-duration n))
             (w (note-wave n))
             (v (note-volume n)))
         (and (real? f) (finite? f) (<= 40.0 f 2400.0)
              (real? d) (finite? d) (> d 0.0) (<= d 2.0)
              (and (memq w audio-waves) #t)
              (real? v) (finite? v) (> v 0.0) (<= v 1.0)))))

(define (valid-scaled-note? n)
  (and (vector? n)
       (= (vector-length n) 4)
       (let ((f (note-freq n))
             (d (note-duration n))
             (w (note-wave n))
             (v (note-volume n)))
         (and (real? f) (finite? f) (<= 40.0 f 2400.0)
              (real? d) (finite? d) (> d 0.0) (<= d 2.0)
              (and (memq w audio-waves) #t)
              (real? v) (finite? v) (<= 0.0 v 1.0)))))

(define expected-cues
  '(chop slash thrust hit miss dodge block stagger knockdown maw-chomp
    harvest graft cast fizzle recall icarian
    step-stone step-ash crypt-drone))

;; Catalog completeness and waves
(check-equal "audio-waves matches Komodo waves"
             '(sine square saw triangle noise)
             audio-waves)
(check-equal "exact 19 cue symbols in order" expected-cues audio-cues)
(check-true "no duplicate cue symbols" (unique-syms? audio-cues))

;; Validate every cue's bounds, determinism, and defensive copying
(for-each
  (lambda (cue)
    (let ((notes (cue-notes cue))
          (again (cue-notes cue)))
      (check-true "cue returns non-empty note list" (and (list? notes) (pair? notes)))
      (check-true "every note within safe Komodo bounds" (all? valid-note? notes))
      (check-equal "cue-notes is deterministic" notes again)
      ;; Mutating returned vector must not leak into subsequent calls
      (let* ((first (car notes))
             (orig-freq (note-freq first)))
        (vector-set! first 0 999.0)
        (check-near "cue-notes returns fresh note copies"
                    orig-freq
                    (note-freq (car (cue-notes cue)))))))
  audio-cues)

;; All 19 cues are pairwise distinct
(check-true "all cues are pairwise distinct"
            (let outer ((cs audio-cues))
              (or (null? cs)
                  (let ((a (cue-notes (car cs))))
                    (and (all? (lambda (other) (not (equal? a (cue-notes other))))
                               (cdr cs))
                         (outer (cdr cs)))))))

;; All 5 wave types appear across the catalog
(let ((all-notes (let loop ((cs audio-cues) (acc '()))
                   (if (null? cs)
                       acc
                       (loop (cdr cs) (append acc (cue-notes (car cs))))))))
  (for-each (lambda (wave)
              (check-true "wave type used in catalog"
                          (any? (lambda (n) (eq? (note-wave n) wave)) all-notes)))
            audio-waves))

;; Domain spot-checks for Lovecraftian character
(let ((drone (cue-notes 'crypt-drone)))
  (check-true "crypt-drone is deep (all freqs <= 100 Hz)"
              (all? (lambda (n) (<= (note-freq n) 100.0)) drone))
  (check-true "crypt-drone is sustained (all durations >= 1.0 s)"
              (all? (lambda (n) (>= (note-duration n) 1.0)) drone)))

(let ((stone (cue-notes 'step-stone))
      (ash (cue-notes 'step-ash)))
  (check-true "step-stone is brief and subtle"
              (all? (lambda (n) (and (<= (note-duration n) 0.1) (<= (note-volume n) 0.25))) stone))
  (check-true "step-ash is brief and subtle"
              (all? (lambda (n) (and (<= (note-duration n) 0.1) (<= (note-volume n) 0.25))) ash)))

(let ((icarian (cue-notes 'icarian)))
  (check-true "icarian starts lower than it peaks"
              (< (note-freq (car icarian)) (note-freq (list-ref icarian 4)))))

(let ((maw (cue-notes 'maw-chomp)))
  (check-true "maw-chomp includes noise crunch"
              (any? (lambda (n) (eq? (note-wave n) 'noise)) maw))
  (check-true "maw-chomp drops to low sub-bass"
              (any? (lambda (n) (<= (note-freq n) 70.0)) maw)))

;; Unknown cues return #f
(check-false "unknown cue symbol returns #f" (cue-notes 'nonexistent))
(check-false "false cue returns #f" (cue-notes #f))

;; scale-cue behavior and safe clamping
(let* ((orig (cue-notes 'hit))
       (same (scale-cue orig 1.0))
       (half (scale-cue orig 0.5))
       (zero (scale-cue orig 0.0))
       (neg (scale-cue orig -2.5))
       (loud (scale-cue orig 10.0)))
  (check-equal "scale by 1.0 preserves cue" orig same)
  (check-equal "scale by 0.5 keeps length" (length orig) (length half))
  (check-true "scale by 0.5 keeps valid scaled notes" (all? valid-scaled-note? half))
  (check-near "scale by 0.5 halves first volume"
              (* 0.5 (note-volume (car orig)))
              (note-volume (car half)))
  (check-near "scale by 0.5 preserves first freq"
              (note-freq (car orig))
              (note-freq (car half)))
  (check-near "scale by 0.5 preserves first duration"
              (note-duration (car orig))
              (note-duration (car half)))
  (check-equal "scale by 0.5 preserves first wave"
               (note-wave (car orig))
               (note-wave (car half)))
  ;; Input must not be mutated
  (vector-set! (car half) 3 0.01)
  (check-true "scale-cue does not mutate source notes"
              (> (note-volume (car orig)) 0.1))
  (check-true "scale by 0.0 zeros all volumes"
              (all? (lambda (n) (= (note-volume n) 0.0)) zero))
  (check-true "negative multiplier clamps to 0.0"
              (all? (lambda (n) (= (note-volume n) 0.0)) neg))
  (check-true "oversized multiplier clamps to 1.0"
              (all? (lambda (n) (= (note-volume n) 1.0)) loud))
  (check-equal "scale empty list returns empty" '() (scale-cue '() 0.5))
  (check-equal "scale #f returns empty" '() (scale-cue #f 0.5))
  ;; Non-finite multipliers
  (let ((pos-inf (scale-cue orig +inf.0))
        (neg-inf (scale-cue orig -inf.0))
        (nan-val (scale-cue orig +nan.0)))
    (check-true "scale by +inf stays valid and clamped to 1.0"
                (all? (lambda (n) (and (valid-scaled-note? n) (= (note-volume n) 1.0))) pos-inf))
    (check-true "scale by -inf stays valid and clamped to 0.0"
                (all? (lambda (n) (and (valid-scaled-note? n) (= (note-volume n) 0.0))) neg-inf))
    (check-true "scale by NaN stays valid and clamped to 0.0"
                (all? (lambda (n) (and (valid-scaled-note? n) (= (note-volume n) 0.0))) nan-val))))

;; Drone scheduler cadence
(let ((s (make-drone-scheduler 4.0)))
  (check-true "drone-scheduler predicate" (drone-scheduler? s))
  (check-false "step 1.5 before interval" (drone-step! s 1.5))
  (check-false "step 2.0 still before interval" (drone-step! s 2.0))
  (check-equal "step 0.5 hits 4.0 beat" 'crypt-drone (drone-step! s 0.5))
  (check-false "immediately after beat waits again" (drone-step! s 1.0))
  ;; Uneven remainder carry: elapsed=1.0, +4.5 -> 5.5 fires and leaves 1.5
  (check-equal "uneven step fires beat and carries remainder" 'crypt-drone (drone-step! s 4.5))
  (check-false "1.5 + 2.4 = 3.9 does not fire" (drone-step! s 2.4))
  (check-equal "3.9 + 0.1 = 4.0 fires" 'crypt-drone (drone-step! s 0.1)))

;; Fractional accumulation (10 x 0.1 with interval 1.0)
(let ((s (make-drone-scheduler 1.0)))
  (let loop ((i 1))
    (cond ((< i 10)
           (check-false "fractional step before 10th" (drone-step! s 0.1))
           (loop (+ i 1)))
          (else
           (check-equal "10th 0.1 step fires crypt-drone" 'crypt-drone (drone-step! s 0.1))))))

;; Multi-interval jump wraps remainder cleanly
(let ((s (make-drone-scheduler 2.0)))
  (check-equal "large dt fires once" 'crypt-drone (drone-step! s 5.0))
  ;; elapsed should be 1.0 after wrapping 5.0 mod 2.0
  (check-false "wrapped remainder 1.0 + 0.9 < 2.0" (drone-step! s 0.9))
  (check-equal "wrapped remainder 1.9 + 0.1 = 2.0 fires" 'crypt-drone (drone-step! s 0.1)))

;; Non-positive dt ignored without regressing state
(let ((s (make-drone-scheduler 2.0)))
  (check-false "advance to 1.5" (drone-step! s 1.5))
  (check-false "zero dt ignored" (drone-step! s 0.0))
  (check-false "negative dt ignored" (drone-step! s -1.0))
  (check-equal "remaining 0.5 still fires" 'crypt-drone (drone-step! s 0.5)))

;; Invalid intervals fall back safely to 1.0
(let ((s0 (make-drone-scheduler 0))
      (sn (make-drone-scheduler -2.0)))
  (check-false "zero interval fallback < 1.0" (drone-step! s0 0.5))
  (check-equal "zero interval fallback fires at 1.0" 'crypt-drone (drone-step! s0 0.5))
  (check-false "negative interval fallback < 1.0" (drone-step! sn 0.5))
  (check-equal "negative interval fallback fires at 1.0" 'crypt-drone (drone-step! sn 0.5)))

;; Audio mixer state, muting, and clamping
(let ((m (make-audio-mixer)))
  (check-true "audio-mixer predicate" (audio-mixer? m))
  (check-false "mixer starts unmuted" (mixer-muted? m))
  (check-near "mixer starts at volume 1.0" 1.0 (mixer-volume m))
  (check-equal "unmuted volume 1.0 returns full cue"
               (cue-notes 'cast)
               (mixer-cue-notes m 'cast))
  (check-equal "unknown cue on mixer returns empty" '() (mixer-cue-notes m 'nonexistent))

  (check-near "set volume to 0.5" 0.5 (mixer-set-volume! m 0.5))
  (check-near "mixer-volume reads 0.5" 0.5 (mixer-volume m))
  (check-equal "mixer scales cue by 0.5"
               (scale-cue (cue-notes 'maw-chomp) 0.5)
               (mixer-cue-notes m 'maw-chomp))

  ;; Mute returns empty list for all cues while preserving volume
  (check-true "toggle mute turns mute on" (mixer-toggle-mute! m))
  (check-true "mixer-muted? is #t" (mixer-muted? m))
  (for-each (lambda (cue)
              (check-equal "muted mixer returns empty cue" '() (mixer-cue-notes m cue)))
            audio-cues)
  (check-near "muting preserves volume" 0.5 (mixer-volume m))

  ;; Unmute restores scaled cues
  (check-false "toggle mute turns mute off" (mixer-toggle-mute! m))
  (check-false "mixer-muted? is #f" (mixer-muted? m))
  (check-equal "unmuted mixer restores scaled cue"
               (scale-cue (cue-notes 'recall) 0.5)
               (mixer-cue-notes m 'recall))

  ;; Clamping mixer volume
  (check-near "negative volume clamps to 0.0" 0.0 (mixer-set-volume! m -0.5))
  (check-near "mixer-volume reads 0.0" 0.0 (mixer-volume m))
  (check-true "volume 0.0 yields zero-volume notes"
              (all? (lambda (n) (= (note-volume n) 0.0)) (mixer-cue-notes m 'hit)))
  (check-near "oversized volume clamps to 1.0" 1.0 (mixer-set-volume! m 2.5))
  (check-near "mixer-volume reads 1.0" 1.0 (mixer-volume m))
  (check-equal "clamped volume 1.0 returns full cue"
               (cue-notes 'hit)
               (mixer-cue-notes m 'hit)))

(check-done)
