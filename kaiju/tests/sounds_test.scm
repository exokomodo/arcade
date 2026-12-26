;; Checks the ambient loops' WAV files: format, level, and a seam that doesn't click.
(import (scheme base) (scheme file) (check))

(define (read-wav name)
  (let* ((port (open-binary-input-file (string-append "kaiju/sounds/" name ".wav")))
         (bytes (read-bytevector 2000000 port)))
    (close-port port)
    bytes))
(define (u16 b i) (+ (bytevector-u8-ref b i) (* 256 (bytevector-u8-ref b (+ i 1)))))
(define (u32 b i) (+ (u16 b i) (* 65536 (u16 b (+ i 2)))))
(define (sample b i) (let ((v (u16 b (+ 44 (* 2 i))))) (if (< v 32768) v (- v 65536))))

(for-each
 (lambda (name)
   (let* ((b (read-wav name)) (n (quotient (- (bytevector-length b) 44) 2)))
     (check-equal "PCM" 1 (u16 b 20))
     (check-equal "mono" 1 (u16 b 22))
     (check-equal "44.1 kHz" 44100 (u32 b 24))
     (check-equal "16-bit" 16 (u16 b 34))
     (check-equal "data size" (* 2 n) (u32 b 40))
     (let loop ((i 1) (peak 0) (jump 0))
       (if (< i n)
           (loop (+ i 1) (max peak (abs (sample b i))) (max jump (abs (- (sample b i) (sample b (- i 1))))))
           (begin
             (check-true "audible" (> peak 3000))
             (check-true "peak under 0.95" (< peak (* 0.95 32767)))
             (check-true "seam is no rougher than the rest" (<= (abs (- (sample b 0) (sample b (- n 1)))) jump)))))))
 '("wind" "space_amb"))
(check-done)
