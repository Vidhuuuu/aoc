(use-modules (ice-9 textual-ports))

(define (solve)
  (let* ([input (call-with-input-file
                  "../input/day2/real"
                  (lambda (p) (get-line p)))]
         [program (string->list input)]
         ; roygbv
         [waypoints #(#\r #\o #\y #\g #\b #\v)]
         [n (vector-length waypoints)]
         [distances (let ([ht (make-hash-table)])
                      (let loop ([i 0])
                        (when (< i n)
                          (let make ([j (modulo (1+ i) n)]
                                     [value 1])
                            (when (<= value n)
                              (hash-set! ht
                                         (cons (vector-ref waypoints i)
                                               (vector-ref waypoints j))
                                         value)
                              (make (modulo (1+ j) n) (1+ value))))
                          (loop (1+ i))))
                      ht)])
    (format #t
            "part 1: ~A~%"
            (let exec ([program program]
                       [last #\r]
                       [total 0])
              (if (null? program)
                  total
                  (let ([ins (car program)])
                    (exec (cdr program)
                          ins
                          (+ total
                             (hash-ref distances (cons last ins))))))))
    (format #t
            "part 2: ~A~%"
            (let ([freq (make-hash-table)])
              (for-each (lambda (ins)
                          (hashv-set! freq
                                      ins
                                      (1+ (hashv-ref freq ins 0))))
                        program)
              ; #\r | #\v #\b #\g #\y #\o
              (let loop ([other (reverse (cdr (vector->list waypoints)))]
                         [last #\r]
                         [total (* (hashv-ref freq #\r) n)])
                (if (null? other)
                    total
                    (let ([curr (car other)])
                      (if (hashv-ref freq curr)
                          (loop (cdr other) curr (+ total
                                                    (hash-ref distances (cons last curr))
                                                    (* (1- (hashv-ref freq curr)) n)))
                          (loop (cdr other) last total)))))))))

(solve)
