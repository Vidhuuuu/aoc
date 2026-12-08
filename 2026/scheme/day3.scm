(use-modules (ice-9 textual-ports))

(define (solve)
  (let* ([input (call-with-input-file
                  "../input/day3/real"
                  (lambda (p)
                    (let loop ([line (get-line p)]
                               [acc '()])
                      (if (eof-object? line)
                          (reverse acc)
                          (loop (get-line p) (cons line acc))))))]
         [n (length input)]
         [grid (let ([v (make-vector n)])
                 (let loop ([rows input]
                            [i 0])
                   ; (when (not (null? rows))
                   (when (< i n)
                     (vector-set! v
                                  i
                                  (apply vector (string->list (car rows))))
                     (loop (cdr rows) (1+ i))))
                 v)]
         [tree? (lambda (grid r c)
                  (char=? (vector-ref (vector-ref grid r) c) #\#))])
    (format #t
            "part 1: ~A~%"
            (do ([r 0 (1+ r)]
                 [squares-count 0])
                ((= r n) squares-count)
              (do ([c 0 (1+ c)])
                  ((= c n))
                  (when (tree? grid r c)
                    (do ([d (1+ c) (1+ d)])
                        ((= d n))
                        (when (tree? grid r d)
                          (let ([new-r (+ r (- d c))])
                            (when (and (< new-r n)
                                       (tree? grid new-r c)
                                       (tree? grid new-r d))
                              (set! squares-count (1+ squares-count))))))))))
    (format #t
            "part 2: ~A~%"
            (let ([trees (let loop ([r 0]
                                    [c 0]
                                    [acc '()])
                           (if (= r n)
                               (reverse acc)
                               (if (= c n)
                                   (loop (1+ r) 0 acc)
                                   (if (tree? grid r c)
                                       (loop r (1+ c) (cons (cons r c) acc))
                                       (loop r (1+ c) acc)))))]
                  [in-bounds? (lambda (r c)
                                (and (>= r 0) (< r n) (>= c 0) (< c n)))]
                  [squares-count 0])
              (let outer ([p (car trees)]
                          [others (cdr trees)])
                (when (not (null? others))
                  (let inner ([q (car others)]
                              [others (cdr others)])
                    (let* ([dr (- (car q) (car p))]
                           [dc (- (cdr q) (cdr p))]

                           [r3 (- (car q) dc)]
                           [c3 (+ (cdr q) dr)]
                           [r4 (- (car p) dc)]
                           [c4 (+ (cdr p) dr)]

                           [r3-alt (+ (car q) dc)]
                           [c3-alt (- (cdr q) dr)]
                           [r4-alt (+ (car p) dc)]
                           [c4-alt (- (cdr p) dr)])
                      (when (and (in-bounds? r3 c3)
                                 (in-bounds? r4 c4)
                                 (tree? grid r3 c3)
                                 (tree? grid r4 c4))
                        (set! squares-count (1+ squares-count)))

                      (when (and (in-bounds? r3-alt c3-alt)
                                 (in-bounds? r4-alt c4-alt)
                                 (tree? grid r3-alt c3-alt)
                                 (tree? grid r4-alt c4-alt))
                        (set! squares-count (1+ squares-count))))
                    (when (not (null? others))
                      (inner (car others) (cdr others))))
                  (outer (car others) (cdr others))))
              (/ squares-count 4)))))
