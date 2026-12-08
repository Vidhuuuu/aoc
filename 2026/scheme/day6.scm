(use-modules (ice-9 textual-ports)
             (ice-9 q)
             (srfi srfi-1))

; x--x--x
; |  |  |
; x--C--x
; |  |  |
; x--x--x
; 
; x--x--x--x
; |  |  |  |
; x--x--x--x
; |  |  |  |
; x--x--x--x
; |  |  |  |
; x--x--x--x
; 
; a--.--a--.--a  b--.--b--.--b  .--.--.--.--c  d--.--.--.--.
; |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |
; .--a--.--a--.  .--b--.--b--.  .--.--.--c--.  .--d--.--.--.
; |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |
; a--.--a--.--.  .--.--b--.--b  .--.--c--.--c  d--.--d--.--.
; |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |
; .--a--.--.--.  .--.--.--b--.  .--c--.--c--.  .--d--.--d--.
; |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |
; a--.--.--.--.  .--.--.--.--b  c--.--c--.--c  d--.--d--.--d
; 
; x--x--x--x--x--x--x
; |  |  |  |  |  |  |
; x--x--x--x--x--x--x
; |  |  |  |  |  |  |
; x--x--x--x--x--x--x
; |  |  |  |  |  |  |
; x--x--x--C--x--x--x
; |  |  |  |  |  |  |
; x--x--x--x--x--x--x
; |  |  |  |  |  |  |
; x--x--x--x--x--x--x
; |  |  |  |  |  |  |
; x--x--x--x--x--x--x

; (define (manhattan x1 y1 x2 y2)
;   (+ (abs (- x2 x1))
;      (abs (- y2 y1))))

(define (part1 lights)
  (let* ([corners
           (hash-fold (lambda (k v acc)
                        (if (= (length v) 2)
                            (cons k acc)
                            acc))
                      '()
                      lights)]
         [n (+ 2 (/ (hash-fold (lambda (k v acc)
                                 (if (= (length v) 3)
                                     (1+ acc)
                                     acc))
                               0
                               lights)
                    4))])
    ; (format #t "corners=~A, n=~A~%" corners n)
    (apply lset-intersection
           eqv?
           (map (lambda (c)
                  (let ([q (make-q)]
                        [visited (make-hash-table)])
                    (enq! q (cons c 0))
                    (hashv-set! visited c #t)
                    (let bfs ([acc '()])
                      (if (q-empty? q)
                          acc
                          (let* ([curr  (deq! q)]
                                 [light (car curr)]
                                 [dist  (cdr curr)])
                            (cond
                              [(> dist (1- n)) acc]
                              [(= dist (1- n))
                               (bfs (cons light acc))]
                              [else
                                (for-each
                                  (lambda (nb)
                                    (unless (hashv-ref visited nb)
                                      (enq! q (cons nb (1+ dist)))
                                      (hashv-set! visited nb #t)))
                                  (hashv-ref lights light '()))
                                (bfs acc)]))))))
                corners))))

; 4---9---2
; |   |   |
; 1---6---5
; |   |   |
; 3---8---7

(define light-1 (cons 47 30))
(define light-2 (cons 29 59))
(define light-3 (cons 56 35))

(define transformations
  (map (lambda (f)
         (lambda (pt)
           (f (car pt) (cdr pt))))
       (list
         (lambda (a b) (cons a b))            ; rotate 0 degrees
         (lambda (a b) (cons b (- a)))        ; rotate 90 degrees (clockwise)
         (lambda (a b) (cons (- a) (- b)))    ; rotate 180 degrees
         (lambda (a b) (cons (- b) a))        ; rotate 90 degrees (counter clockwise)
         (lambda (a b) (cons (- a) b))        ; reflect vertically
         (lambda (a b) (cons a (- b)))        ; reflect horizontally
         (lambda (a b) (cons b a))            ; reflect main diagonal (\)
         (lambda (a b) (cons (- b) (- a)))))) ; reflect anti-diagonal (/)

(define (part2 lights)
        ; key -> (x y)
  (let ([pos (make-hash-table)]
        ; (current parent)
        [q (make-q)]
        [shared-neighbour?
          (lambda (a b skip)
            (find (lambda (x)
                    (and (not (eqv? x skip))
                         (memv x (hashv-ref lights b))))
                  (hashv-ref lights a)))]
        [p+ (lambda (a b)
              (cons (+ (car a) (car b))
                    (+ (cdr a) (cdr b))))]
        [p- (lambda (a b)
              (cons (- (car a) (car b))
                    (- (cdr a) (cdr b))))])
    ; start at 1, fix it at (0, 0)
    (hashv-set! pos 1 (cons 0 0))

    ; now fix all of it's neighbours
    (let* ([ns (hashv-ref lights 1 '())]
           [a    (car ns)]
           [rest (cdr ns)]
           [b    (find (lambda (x)
                         (shared-neighbour? a x 1))
                       rest)])
      (hashv-set! pos a (cons 1 0))
      (for-each (lambda (x)
                  (hashv-set! pos
                              x
                              (cond [(not (shared-neighbour? a x 1)) (cons -1 0)]
                                    [(eqv? x b) (cons 0 1)]
                                    [else (cons 0 -1)])))
                rest)
      (for-each (lambda (x)
                  (enq! q (cons x 1)))
                ns))
    (let bfs ()
      (unless (q-empty? q)
        (let* ([item (deq! q)]
               [curr (car item)]
               [p    (cdr item)])
          (for-each
            (lambda (x)
              (unless (hashv-ref pos x)
                (let ([y (shared-neighbour? p x curr)])
                  (hashv-set! pos
                              x
                              (if y
                                  ; y---x
                                  ; |   |
                                  ; p---curr
                                  (p+ (hashv-ref pos curr)
                                      (p- (hashv-ref pos y) (hashv-ref pos p)))
                                  ; p---curr---x
                                  (p+ (hashv-ref pos curr)
                                      (p- (hashv-ref pos curr) (hashv-ref pos p)))))
                  (enq! q (cons x curr)))))
            (hashv-ref lights curr '()))
          (bfs))))
    (let* ([dummy-2 (hashv-ref pos 2)]
           [dummy-3 (hashv-ref pos 3)]
           [real-2  (p- light-2 light-1)]
           [real-3  (p- light-3 light-1)]
           [t       (find (lambda (t)
                            (and (equal? (t dummy-2) real-2)
                                 (equal? (t dummy-3) real-3)))
                          transformations)])
      (if t
          (p+ (t (hashv-ref pos 2026))
              light-1)
          #f))))

(let* ([input (call-with-input-file
                "../input/day6/real"
                (lambda (p)
                  (let loop ([l (get-line p)]
                             [acc '()])
                    (if (eof-object? l)
                        (reverse acc)
                        (loop (get-line p) (cons l acc))))))]
       [lights (let* ([ht (make-hash-table)]
                      [add-link! (lambda (u v)
                                   (let ([curr (hashv-ref ht u '())])
                                     (unless (memv v curr)
                                       (hashv-set! ht u (cons v curr)))))])
                 (for-each (lambda (s)
                             (let* ([parts  (string-split s #\-)]
                                    [light  (string->number (car parts))]
                                    [linked (map
                                              string->number
                                              (string-split (cadr parts) #\,))])
                               (for-each (lambda (other)
                                           (add-link! light other)
                                           (add-link! other light))
                                         linked)))
                           input)
                 ht)])
  ; (hash-for-each (lambda (k v)
  ;                  (format #t "~A -> ~A~%" k v))
  ;                lights)
  (part2 lights))

#|
  (let ([pos (make-hash-table)]
        [shared-neighbour? (lambda (a b skip)
                             (find (lambda (x)
                                     (and (not (eqv? x skip))
                                          (memv x (hashv-ref lights b '()))))
                                   (hashv-ref lights a '())))])
    (hashv-set! pos 1 (cons 0 0))
    (let* ([ns (hashv-ref lights 1 '())]
           [first-nb (car ns)]
           [used-perp? #f])
      (hashv-set! pos first-nb (cons 1 0))
      (for-each
        (lambda (n)
          (if (shared-neighbour? first-nb n 1)
              (if (not used-perp?)
                  (begin
                    (set! used-perp? #t)
                    (hashv-set! pos n (cons 0 1)))
                  (hashv-set! pos n (cons 0 -1)))
              (hashv-set! pos n (cons -1 0))))
        (cdr ns))
      (for-each
        (lambda (node)
          (format #t "~A -> ~A~%" node (hashv-ref pos node)))
        (cons 1 ns)))))
  (format #t
          "part 2: ~A~%"
          (letrec* ([bfs (lambda (source target)
                           (let ([q (make-q)]
                                 [visited (make-hash-table)])
                             (enq! q (cons source 0))
                             (hashv-set! visited source #t)
                             (let f ()
                               (if (q-empty? q)
                                   #f
                                   (let* ([curr  (deq! q)]
                                          [light (car curr)]
                                          [dist  (cdr curr)])
                                     (if (eqv? light target)
                                         dist
                                         (begin
                                           (for-each (lambda (nb)
                                                       (unless (hashv-ref visited nb)
                                                         (enq! q (cons nb (1+ dist)))
                                                         (hashv-set! visited nb #t)))
                                                     (hashv-ref lights light '()))
                                           (f))))))))]
                    [light-1 (cons 47 30)]
                    [light-2 (cons 29 59)]
                    [light-3 (cons 56 35)]
                    [light-11 (cons 42 27)]
                    ; [target 11]
                    [target 2026]
                    [d1 (bfs 1 target)]
                    [d2 (bfs 2 target)]
                    [d3 (bfs 3 target)]
                    [d11 (bfs 11 target)]
                    [candidates (let loop ([dr 0]
                                           [acc '()])
                                  (if (> dr d1)
                                      acc
                                      (let* ([dc (- d1 dr)]
                                             [r (car light-1)]
                                             [c (cdr light-1)]
                                             [points (list
                                                       (cons (+ r dr) (+ c dc))
                                                       (cons (+ r dr) (- c dc))
                                                       (cons (- r dr) (+ c dc))
                                                       (cons (- r dr) (- c dc)))])
                                        (loop (1+ dr) (append points acc)))))])
            ; (format #t "d1=~A, d2=~A, d3=~A, d11=~A~%" d1 d2 d3 d11)
            (filter (lambda (pt)
                      (let ([r (car pt)]
                            [c (cdr pt)])
                        (and (= (manhattan r c (car light-2) (cdr light-2)) d2)
                             (= (manhattan r c (car light-3) (cdr light-3)) d3)
                             (= (manhattan r c (car light-11) (cdr light-11)) d11))))
                    candidates))))
|#
