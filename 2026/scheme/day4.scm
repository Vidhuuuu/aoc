(use-modules (ice-9 textual-ports))

(define (string->vector s)
  (list->vector (string->list s)))

; naive
(define *colors* '(#\r #\o #\y #\g #\b #\v))

(define (repeating-prefix v)
  (let ([n (vector-length v)])
    (let try ([len 1])
      (if (= len n)
          v
          (let check ([i 0])
            (cond [(= i n) (vector-copy v 0 len)]
                  [(char=? (vector-ref v i)
                           (vector-ref v (modulo i len)))
                   (check (1+ i))]
                  [else (try (1+ len))]))))))

(define (permute v)
  (let* ([n (vector-length v)]
         [best n])
    (let step ([i 0])
      (cond [(= i n) (set! best
                       (min best (vector-length (repeating-prefix v))))]
            [(char=? (vector-ref v i) #\?)
             (for-each (lambda (color)
                         (vector-set! v i color)
                         (step (1+ i)))
                       *colors*)
             (vector-set! v i #\?)]
            [else (step (1+ i))]))
    best))

(define (all-? v)
  (let ([n (vector-length v)])
    (call/cc (lambda (break)
               (let loop ([i 0])
                 (cond [(= i n) #t]
                       [(not (char=? (vector-ref v i) #\?)) (break #f)]
                       [else (loop (1+ i))]))))))

; much faster
(define (min-instructions v)
  (let ([n (vector-length v)])
    (let try ([k 1])
      (if (= k n)
          n
          (let shift ([base 0])
            (if (= base k)
                k
                (let check ([i base]
                            [fixed #f])
                  (cond [(>= i n) (shift (1+ base))]
                        [(char=? (vector-ref v i) #\?)
                         (check (+ i k) fixed)]
                        [(not fixed)
                         (check (+ i k) (vector-ref v i))]
                        [(char=? (vector-ref v i) fixed)
                         (check (+ i k) fixed)]
                        [else (try (1+ k))]))))))))

(define (solve)
  (let* ([input (call-with-input-file
                  "../input/day4/real"
                  (lambda (p)
                    (let loop ([l (get-line p)]
                               [acc '()])
                      (if (eof-object? l)
                          (reverse acc)
                          (loop (get-line p) (cons l acc))))))]
         [barcodes (map string->vector input)]
         [giant-barcode (string->vector (apply string-append input))])
    ; (apply + (map (lambda (bc)
    ;                 (if (all-? bc)
    ;                     1
    ;                     (permute bc)))
    ;               barcodes)))
    (format #t "part 1: ~A~%" (apply + (map min-instructions barcodes)))
    (format #t "part 2: ~A~%" (min-instructions giant-barcode))))

(solve)
