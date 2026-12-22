;; Axis-aligned boxes. A body is anything player bullets and the pod can damage.
(define-library (rogue-type collision)
  (export aabb-overlap? point-in-rect?
          make-body body-x body-x-set! body-y body-y-set! body-w body-h
          body-hp body-alive? body-hit!)
  (import (scheme base))
  (begin
    (define (aabb-overlap? ax ay aw ah bx by bw bh)
      (and (< ax (+ bx bw))
           (> (+ ax aw) bx)
           (< ay (+ by bh))
           (> (+ ay ah) by)))

    (define (point-in-rect? px py x y w h)
      (and (<= x px (+ x w))
           (<= y py (+ y h))))

    (define-record-type <body>
      (make-body x y w h hp)
      body?
      (x body-x body-x-set!)
      (y body-y body-y-set!)
      (w body-w)
      (h body-h)
      (hp body-hp %hp-set!))

    (define (body-alive? b)
      (> (body-hp b) 0))

    ;; Returns #t when the hit kills.
    (define (body-hit! b damage)
      (%hp-set! b (- (body-hp b) damage))
      (not (body-alive? b)))))
