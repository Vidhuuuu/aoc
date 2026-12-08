(use-modules (ice-9 textual-ports)
             (ice-9 q)
             (srfi srfi-1))

(define (char-in-string? s c)
  (string-any (lambda (x) (char=? x c)) s))

(define (shave-off s l r)
  (string-drop-right (string-drop s l) r))

; 'apnd    [A]
; 'mul     [*A]
; 'div     [/A]
; 'repl    [A->B]
; 'oct     [oct]
; 'bksp    [bksp]
(define (make-button s)
  (cond [(char-in-string? s #\*)
         (cons 'mul 
               (string->number (shave-off s 2 1)))]
        [(char-in-string? s #\/)
         (cons 'div
               (string->number (shave-off s 2 1)))]
        [(char-in-string? s #\-)
         (let* ([parts (string-split s #\-)]
                [left  (shave-off (car parts) 1 0)]
                [right (shave-off (cadr parts) 1 1)])
           (cons 'repl (cons (string->number left)
                             (string->number right))))]
        [(char-in-string? s #\o) (cons 'oct '())]
        [(char-in-string? s #\b) (cons 'bksp '())]
        [else
          (cons 'apnd (string->number (shave-off s 1 1)))]))

(define (decimal->octal n)
    (string->number (number->string n 8)))

(define (press button display-val)
  (let ([type (car button)]
        [val  (cdr button)])
    (case type
      [(apnd) (+ (* display-val 10) val)]
      [(mul)  (* display-val val)]
      [(div)  (quotient display-val val)]
      [(repl) (let ([old (integer->char (+ (car val)
                                           (char->integer #\0)))]
                    [new (integer->char (+ (cdr val)
                                           (char->integer #\0)))])
                 (string->number
                   (string-map (lambda (c)
                                 (if (char=? c old)
                                     new
                                     c))
                               (number->string display-val))))]
      [(oct)  (decimal->octal display-val)]
      [(bksp) (quotient display-val 10)])))

(define (digit-count n)
  (string-length (number->string n)))

(let* ([input (call-with-input-file
                "../input/day5/real"
                (lambda (p)
                  (get-line p)))]
       [parts (string-split input #\Space)]
       [buttons (map make-button parts)])
  ; (press (cadddr buttons)
  ;        (press (cadr buttons)
  ;               (press (car buttons)
  ;                       0))))
  ; (fold press 0 '()))
  (format #t
          "part 1: ~A~%"
          (let ([numbers (make-hash-table)])
            (let generate ([curr '()]
                           [depth 0])
              (hashv-set! numbers (fold press 0 curr) #t)
              (when (< depth 3)
                (for-each (lambda (b)
                            (generate (append curr (list b))
                                      (1+ depth)))
                          buttons)))
            ; (hash-for-each (lambda (k v)
            ;                  (format #t "~A -> ~A~%" k v))
            ;                numbers)))
            (hash-fold (lambda (k v acc) (+ acc k))
                       0
                       numbers)))
  (format #t
          "part 2: ~A~%"
          (let ([q (make-q)]
                [visited (make-hash-table)])
            (enq! q 0)
            (hashv-set! visited 0 #t)
            (let bfs ()
              (unless (q-empty? q)
                (let ([curr (deq! q)])
                  (for-each
                    (lambda (b)
                      (let ([nxt (press b curr)])
                        (when (and (<= (digit-count nxt) 4)
                                   (not (hash-ref visited nxt #f)))
                          (enq! q nxt)
                          (hashv-set! visited nxt #t))))
                    buttons)
                  (bfs))))
            (hash-fold (lambda (k v acc) (+ acc k))
                       0
                       visited))))
