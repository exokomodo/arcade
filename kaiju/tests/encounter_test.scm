(import (scheme base) (scheme inexact) (check) (kaiju space) (kaiju encounter))

(define dt (/ 1.0 60.0))

(define (approx? a b eps) (< (abs (- a b)) eps))

(define (enc-snapshot enc)
  (and enc
       (list (encounter-species enc)
             (encounter-x enc)
             (encounter-y enc)
             (encounter-size enc)
             (encounter-hp enc))))

;; -- All three species -----------------------------------------------------------------------
(check-equal "three space species"
             '(void-stalker nebula-leviathan moon-wurm)
             encounter-species-list)
(check-true "species size ordering"
            (< (species-size 'void-stalker)
               (species-size 'nebula-leviathan)
               (species-size 'moon-wurm)))
(check-true "species HP ordering"
            (< (species-max-hp 'void-stalker)
               (species-max-hp 'nebula-leviathan)
               (species-max-hp 'moon-wurm)))
(check-true "moon-wurm is moon-sized" (>= (species-size 'moon-wurm) 3.0))

(for-each
 (lambda (sp)
   (let ((e (make-encounter sp 4.0 50.0)))
     (check-true "is encounter" (encounter? e))
     (check-equal "species stored" sp (encounter-species e))
     (check-equal "starts approaching" 'approach (encounter-mood e))
     (check-false "no initial move" (encounter-move e))
     (check-false "not winding" (encounter-winding? e))
     (check-true "active initially" (encounter-active? e))
     (check-false "alive initially" (encounter-dead? e))
     (check-near "full hp" (species-max-hp sp) (encounter-hp e))
     (check-near "max hp matches" (species-max-hp sp) (encounter-max-hp e))
     (check-near "spawn-y recorded" 50.0 (encounter-spawn-y e))
     (check-near "zero initial progress" 0.0 (encounter-progress e))
     (check-true "positive hurl damage" (> (encounter-hurl-damage e) 0.0))))
 encounter-species-list)

;; -- Spawn determinism & distribution --------------------------------------------------------
(for-each
 (lambda (seed)
   (check-equal "deterministic spawn"
                (enc-snapshot (encounter-spawn-for-trip seed 0 1 250.0))
                (enc-snapshot (encounter-spawn-for-trip seed 0 1 250.0))))
 '(1 2 3 7 19 42 99))

;; Float inputs should coerce cleanly without crashing integer hash.
(check-equal "float args coerce deterministically"
             (enc-snapshot (encounter-spawn-for-trip 12.0 1.0 2.0 1000.0))
             (enc-snapshot (encounter-spawn-for-trip 12 1 2 1000)))

(let ((saw-none #f)
      (seen '()))
  (for-each
   (lambda (h)
     (do ((seed 0 (+ seed 1))) ((= seed 60))
       (let ((e (encounter-spawn-for-trip seed (modulo seed 3) (modulo (+ seed 1) 5) h)))
         (if (not e)
             (set! saw-none #t)
             (begin
               (let ((sp (encounter-species e)))
                 (unless (memq sp seen) (set! seen (cons sp seen))))
               (check-true "spawn x inside lane" (<= (abs (encounter-x e)) lane))
               (check-true "spawn y well inside trip"
                           (< 20.0 (encounter-y e) (- trip-length 20.0))))))))
   '(250.0 1000.0 2250.0))
  (check-true "some trips are quiet" saw-none)
  (check-true "void-stalker spawns" (and (memq 'void-stalker seen) #t))
  (check-true "nebula-leviathan spawns" (and (memq 'nebula-leviathan seen) #t))
  (check-true "moon-wurm spawns" (and (memq 'moon-wurm seen) #t)))

;; -- Approach -> Stalk -> Attack lifecycle ---------------------------------------------------
(for-each
 (lambda (sp)
   (let ((e (make-encounter sp 8.0 60.0)))
     ;; Far ahead: stays in approach quietly.
     (do ((i 0 (+ i 1))) ((= i 60))
       (check-false "waits quietly while far" (encounter-step! e 0.0 10.0 1.8 dt 0.2)))
     (check-equal "still approaching" 'approach (encounter-mood e))
     ;; Move player close and cruise unboosted; encounter should stalk and strike.
     (let loop ((i 0) (fy 48.0) (saw-stalk? #f) (saw-attack? #f) (strikes '()))
       (if (>= i (* 60 8))
           (begin
             (check-true "entered stalk" saw-stalk?)
             (check-true "entered attack" saw-attack?)
             (check-true "emitted at least one strike" (pair? strikes)))
           (let ((ev (encounter-step! e 0.0 fy 1.8 dt 0.25))
                 (m (encounter-mood e)))
             (loop (+ i 1)
                   (+ fy (* 1.8 dt))
                   (or saw-stalk? (eq? m 'stalk))
                   (or saw-attack? (eq? m 'attack))
                   (if ev (cons ev strikes) strikes)))))))
 encounter-species-list)

;; -- Windup/telegraph -> strike transitions & ram/breath/hurl events -------------------------
(define (run-move! sp kind)
  (let ((e (make-encounter sp 0.0 54.0)))
    (encounter-start-move! e kind)
    (check-equal "move starts in attack" 'attack (encounter-mood e))
    (check-true "starts winding up" (encounter-winding? e))
    (let loop ((t 0.0)
               (prev-prog 0.0)
               (windup-events '())
               (active-events '())
               (wound-time #f))
      (if (or (not (eq? (encounter-mood e) 'attack)) (> t 6.0))
          (list e windup-events (reverse active-events) wound-time)
          (let* ((was-wind? (encounter-winding? e))
                 (ev (encounter-step! e 0.0 50.0 1.8 dt 0.3))
                 (now-wind? (encounter-winding? e))
                 (prog (encounter-progress e)))
            (when (and was-wind? now-wind?)
              (check-true "progress increases in windup" (>= prog prev-prog))
              (check-true "windup stays below 0.3" (< prog 0.31)))
            (loop (+ t dt)
                  prog
                  (if (and now-wind? ev) (cons ev windup-events) windup-events)
                  (if ev (cons ev active-events) active-events)
                  (if (and (not wound-time) was-wind? (not now-wind?)) t wound-time)))))))

(define ram-dmgs '())
(define hurl-radii '())

(for-each
 (lambda (sp)
   ;; RAM
   (let* ((res (run-move! sp 'ram))
          (e (list-ref res 0))
          (w-evs (list-ref res 1))
          (evs (list-ref res 2))
          (wt (list-ref res 3)))
     (check-equal "ram silent during windup" '() w-evs)
     (check-true "ram telegraphed >= 0.5s" (and wt (>= wt 0.5)))
     (check-equal "ram fires once" 1 (length evs))
     (let ((ev (car evs)))
       (check-equal "ram tag" 'ram (car ev))
       (let ((dx (list-ref ev 1)) (dy (list-ref ev 2)) (dmg (list-ref ev 3)))
         (check-true "ram unit direction" (approx? 1.0 (sqrt (+ (square dx) (square dy))) 1e-4))
         (check-true "ram aims toward player (-y)" (< dy -0.5))
         (check-true "ram dmg positive" (> dmg 0.0))
         (set! ram-dmgs (cons dmg ram-dmgs))))
     (check-equal "returns to stalk after ram" 'stalk (encounter-mood e))
     (check-false "move cleared after ram" (encounter-move e))
     (check-true "cooldown set after ram" (> (encounter-cooldown e) 0.0)))

   ;; BREATH
   (let* ((res (run-move! sp 'breath))
          (e (list-ref res 0))
          (w-evs (list-ref res 1))
          (evs (list-ref res 2))
          (wt (list-ref res 3)))
     (check-equal "breath silent during windup" '() w-evs)
     (check-true "breath telegraphed >= 0.7s" (and wt (>= wt 0.7)))
     (check-true "breath emits continuously" (> (length evs) 10))
     (let ((first (car evs)) (last (car (reverse evs))))
       (check-equal "breath tag" 'breath (car first))
       (check-true "breath sweeps angle"
                   (> (+ (abs (- (list-ref first 1) (list-ref last 1)))
                         (abs (- (list-ref first 2) (list-ref last 2))))
                      0.1))
       ;; Test breath hit helper along emitted vector vs off to the side and past range.
       (let* ((bx (list-ref first 1))
              (by (list-ref first 2))
              (rng (list-ref first 3))
              (ex (encounter-x e))
              (ey (encounter-y e)))
         (check-true "breath hits target in cone"
                     (encounter-breath-hits? e first (+ ex (* bx 3.0)) (+ ey (* by 3.0)) 0.28))
         (check-false "breath misses far side"
                      (encounter-breath-hits? e first (+ ex (* by -4.0)) (+ ey (* bx 4.0)) 0.28))
         (check-false "breath misses past range"
                      (encounter-breath-hits? e first (+ ex (* bx (+ rng 2.0))) (+ ey (* by (+ rng 2.0))) 0.28))))
     (check-equal "returns to stalk after breath" 'stalk (encounter-mood e)))

   ;; HURL
   (let* ((res (run-move! sp 'hurl))
          (e (list-ref res 0))
          (w-evs (list-ref res 1))
          (evs (list-ref res 2))
          (wt (list-ref res 3)))
     (check-equal "hurl silent during windup" '() w-evs)
     (check-true "hurl telegraphed >= 0.55s" (and wt (>= wt 0.55)))
     (check-equal "hurl fires once" 1 (length evs))
     (let ((ev (car evs)))
       (check-equal "hurl tag" 'hurl (car ev))
       (let ((vx (list-ref ev 1)) (vy (list-ref ev 2)) (rad (list-ref ev 3)))
         (check-true "hurl has nonzero velocity" (> (sqrt (+ (square vx) (square vy))) 4.0))
         (check-true "hurl flies toward player (-y)" (< vy -3.0))
         (check-true "hurl radius positive" (> rad 0.2))
         (set! hurl-radii (cons rad hurl-radii))))
     (check-equal "returns to stalk after hurl" 'stalk (encounter-mood e))))
 encounter-species-list)

;; ram-dmgs and hurl-radii were consed in order (stalker, leviathan, wurm), so reversed is ascending.
(let ((rd (reverse ram-dmgs)) (hr (reverse hurl-radii)))
  (check-true "ram dmg scales by species" (< (list-ref rd 0) (list-ref rd 1) (list-ref rd 2)))
  (check-true "hurl boulder scales by species" (< (list-ref hr 0) (list-ref hr 1) (list-ref hr 2))))

;; -- Mutual recoil ---------------------------------------------------------------------------
(call-with-values (lambda () (apply-recoil 3.0 4.0 0.0 0.0 5.0))
  (lambda (prx pry erx ery)
    (check-near "player recoil x" 3.0 prx)
    (check-near "player recoil y" 4.0 pry)
    (check-near "encounter recoil opposite x" -3.0 erx)
    (check-near "encounter recoil opposite y" -4.0 ery)))

(call-with-values (lambda () (apply-recoil 2.0 2.0 2.0 2.0 4.0))
  (lambda (prx pry erx ery)
    (check-near "coincident player push magnitude" 4.0 (sqrt (+ (square prx) (square pry))))
    (check-near "coincident opposite x" (- prx) erx)
    (check-near "coincident opposite y" (- pry) ery)))

(let ((e (make-encounter 'void-stalker 0.0 50.0)))
  (encounter-hurt! e 1.0)
  (call-with-values (lambda () (encounter-recoil! e 0.0 48.0 6.0))
    (lambda (prx pry)
      (check-near "player pushed -y" -6.0 pry)
      (check-near "player lateral 0" 0.0 prx)
      (check-near "encounter recoil vec y" 6.0 (vector-ref (encounter-recoil e) 1))))
  (let ((y0 (encounter-y e)))
    (encounter-step! e 0.0 48.0 0.0 dt 0.2)
    (check-true "recoil moves encounter away" (> (encounter-y e) y0))
    (let ((r1 (encounter-recoil-y e)))
      (check-true "recoil decays over time" (< r1 6.0))
      (do ((i 0 (+ i 1))) ((= i 120))
        (encounter-step! e 0.0 48.0 0.0 dt 0.2))
      (check-true "recoil settles near zero" (< (abs (encounter-recoil-y e)) 0.05)))))

;; -- Touch helper ----------------------------------------------------------------------------
(let ((e (make-encounter 'moon-wurm 0.0 50.0)))
  (check-true "touches inside moon-wurm radius" (encounter-touches? e 2.5 50.0 0.28))
  (check-false "misses outside moon-wurm radius" (encounter-touches? e 5.0 50.0 0.28)))

;; -- Outrunning / escape through the asteroid field with (kaiju space) -----------------------
(for-each
 (lambda (sp)
   ;; Boosting pulls ahead and forces retreat.
   (let ((f (make-flight))
         (e (make-encounter sp 0.0 4.0)))
     (encounter-hurt! e 1.0)
     (let loop ((i 0) (retreated? #f) (post-retreat-hits 0))
       (if (>= i (* 60 20))
           (begin
             (check-true "boosting outruns encounter" retreated?)
             (check-equal "retreat clears move" #f (encounter-move e))
             (check-equal "no attacks after retreat" 0 post-retreat-hits))
           (begin
             (flight-step! f 0.0 1.0 #t #f dt)
             (let ((ev (encounter-step! e (flight-x f) (flight-y f)
                                        (* 1.8 1.4 2.0) dt 0.4))
                   (now-ret? (eq? (encounter-mood e) 'retreat)))
               (loop (+ i 1)
                     (or retreated? now-ret?)
                     (if (and now-ret? ev) (+ post-retreat-hits 1) post-retreat-hits)))))))
   ;; Cruising unboosted stays engaged.
   (let ((f (make-flight))
         (e (make-encounter sp 0.0 4.0)))
     (encounter-hurt! e 1.0)
     (do ((i 0 (+ i 1))) ((= i (* 60 12)))
       (flight-step! f 0.0 0.0 #f #f dt)
       (encounter-step! e (flight-x f) (flight-y f) 1.8 dt 0.4))
     (check-true "cruising unboosted stays engaged" (encounter-active? e))))
 encounter-species-list)

;; -- Hurt, defeat, and devour reward ---------------------------------------------------------
(let ((e (make-encounter 'void-stalker 0.0 50.0)))
  (check-false "zero damage does nothing" (encounter-hurt! e 0.0))
  (check-equal "still approaching on zero dmg" 'approach (encounter-mood e))
  (check-false "non-lethal hit" (encounter-hurt! e 15.0))
  (check-equal "hit provokes approach -> stalk" 'stalk (encounter-mood e))
  (check-near "hp reduced" 65.0 (encounter-hp e))
  (encounter-start-move! e 'breath)
  (check-true "lethal hit returns #t" (encounter-hurt! e 500.0))
  (check-equal "mood is dead" 'dead (encounter-mood e))
  (check-true "dead predicate true" (encounter-dead? e))
  (check-false "active predicate false" (encounter-active? e))
  (check-false "move cleared on death" (encounter-move e))
  (check-near "hp clamped at 0" 0.0 (encounter-hp e))
  (check-false "second lethal hit returns #f" (encounter-hurt! e 10.0))
  (do ((i 0 (+ i 1))) ((= i 60))
    (check-false "dead emits no strikes" (encounter-step! e 0.0 48.0 1.8 dt 0.2))))

(let ((mults '()) (meals '()))
  (for-each
   (lambda (sp)
     (let ((e (make-encounter sp 0.0 50.0)))
       (for-each
        (lambda (h)
          (call-with-values (lambda () (encounter-reward e h))
            (lambda (mult meal)
              (check-true "mult in (1.0, 1.45]" (and (> mult 1.0) (<= mult 1.45)))
              (check-true "meal in (0.0, 0.10]" (and (> meal 0.0) (<= meal 0.10))))))
        '(250.0 1000.0 2250.0))
       (call-with-values (lambda () (encounter-reward e 250.0))
         (lambda (mult meal)
           (set! mults (cons mult mults))
           (set! meals (cons meal meals))))))
   encounter-species-list)
  (let ((ms (reverse mults)) (ml (reverse meals)))
    (check-true "height reward scales by species" (< (list-ref ms 0) (list-ref ms 1) (list-ref ms 2)))
    (check-true "meal reward scales by species" (< (list-ref ml 0) (list-ref ml 1) (list-ref ml 2)))))

(check-done)
