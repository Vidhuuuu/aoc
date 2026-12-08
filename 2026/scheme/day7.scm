(use-modules (ice-9 textual-ports)
             (srfi srfi-1))

(define (split-on-string s v)
  (let ([cut (string-contains s v)])
    (if cut
        (cons (substring s 0 cut)
              (substring s (+ cut (string-length v))))
        #f)))

; (at      target x . y)
; (from    target base dx . dy)
; (between target left . right)
(define (make-instruction s)
  (let* ([parts    (split-on-string s " is ")]
         [target   (car parts)]
         [raw-inst (cdr parts)]
         [make-point (lambda (x)
                       (apply cons
                              (map string->number
                                   (string-split x #\,))))])
    (cond
      [(string-contains raw-inst "at")
       (cons* 'at
              target
              (make-point (string-drop raw-inst 3)))]
      [(string-contains raw-inst "from")
       (let* ([parts     (split-on-string raw-inst " from ")]
              [raw-delta (car parts)]
              [base      (cdr parts)])
         (cons* 'from
                target
                base
                (make-point raw-delta)))]
      [(string-contains raw-inst "between")
       (let* ([parts (split-on-string (string-drop raw-inst 8)
                                      " and ")]
              [left  (car parts)]
              [right (cdr parts)])
         (cons* 'between
                target
                left
                right))])))

(define tag car)
(define target cadr)

(define x caddr)
(define y cdddr)

(define base caddr)
(define dx cadddr)
(define dy cddddr)

(define left caddr)
(define right cdddr)

; (terms offset)
; term     -> (coef . name)
; terms    -> ((coef1 . name1) (coef2 . name2) ...)
; offset   -> (offset-x . offset-y)
(define (instruction->eqn inst)
  (case (tag inst)
    [(at)
     ; A - (x, y) = 0
     (cons (list (cons 1 (target inst)))
           (cons (- (x inst)) (- (y inst))))]
    [(from)
     ; A - B - (dx, dy) = 0
     (cons (list (cons 1 (target inst))
                 (cons -1 (base inst)))
           (cons (- (dx inst)) (- (dy inst))))]
    [(between)
     ; 2A - B - C = 0
     (cons (list (cons 2 (target inst))
                 (cons -1 (left inst))
                 (cons -1 (right inst)))
           (cons 0 0))]))

(define terms car)
(define offset-x cadr)
(define offset-y cddr)

; known
;   name    -> binding
;   binding -> (k root sx sy)
(define (resolve name known)
  (let loop ([curr name]
             [k 1]
             [sx 0]
             [sy 0]
             [seen '()])
    (if (member curr seen)
        ; cycle
        (cons* k curr sx sy)
        (let ([binding (hash-ref known curr #f)])
          (if (not binding)
              (cons* k curr sx sy)
              (let ([k2    (car binding)]
                    [root2 (cadr binding)]
                    [sx2   (caddr binding)]
                    [sy2   (cdddr binding)])
                ; k * A + (sx, sy)
                ; A = k2 * B + (sx2, sy2)
                ;
                ; k * (k2 * B + (sx2, sy2)) + (sx, sy)
                ; (k * k2 * b + (k * sx2 + sx, k * sy2 + sy)
                (if (zero? k2)
                    (cons* 0 #f (+ (* k sx2) sx) (+ (* k sy2) sy))
                    (loop root2
                          (* k k2)
                          (+ (* k sx2) sx)
                          (+ (* k sy2) sy)
                          (cons curr seen)))))))))

(define (add-coef acc root delta)
  (cond
    [(or (not root) (zero? delta)) acc]
    [(assoc root acc)
     => (lambda (pair)
          (map (lambda (item)
                 (if (equal? (car item) root)
                     (cons root
                           (+ (cdr item) delta))
                     item))
               acc))]
    [else
      (cons (cons root delta) acc)]))

(define (reduce-eqn eqn known)
  (let loop ([rem (terms eqn)]
             [acc '()]
             [rx  (offset-x eqn)]
             [ry  (offset-y eqn)])
    (if (null? rem)
        (cons (filter (lambda (item)
                        (not (zero? (cdr item))))
                      acc)
              (cons rx ry))
        (let* ([term (car rem)]
               [coef (car term)]
               [name (cdr term)]
               [res  (resolve name known)]
               [rk   (car res)]
               [root (cadr res)]
               [sx   (caddr res)]
               [sy   (cdddr res)])
          (loop (cdr rem)
                (add-coef acc root (* coef rk))
                (+ (* coef sx) rx)
                (+ (* coef sy) ry))))))

(define (solve eqns)
  (let ([known (make-hash-table)])
    (let pass ()
      (let ([changed? #f])
        (for-each
          (lambda (eqn)
            (let* ([reduced  (reduce-eqn eqn known)]
                   [ts       (terms reduced)]
                   [rx       (offset-x reduced)]
                   [ry       (offset-y reduced)]
                   [unknowns (length ts)])
              (cond
                ; A * k + (rx, ry) = 0
                ; r = (-rx/k, -ry/k)
                [(= unknowns 1)
                 (let* ([a (caar ts)]
                        [k (cdar ts)])
                   (when (and (not (zero? k))
                              (not (hash-ref known a)))
                     (hash-set! known
                                a
                                (cons* 0
                                       #f
                                       (/ (- rx) k)
                                       (/ (- ry) k)))
                     (set! changed? #t)))]
                ; A * k1 + B * k2 + (rx, ry) = 0
                ; A = (-k2/k1) * B + (-rx/k1, -ry/k1)
                [(= unknowns 2)
                 (let* ([a  (caar ts)]
                        [k1 (cdar ts)]
                        [b  (caadr ts)]
                        [k2 (cdadr ts)])
                   (when (and (not (zero? k1))
                              (not (equal? a b))
                              (not (hash-ref known a)))
                     (hash-set! known
                                a
                                (cons* (/ (- k2) k1)
                                       b
                                       (/ (- rx) k1)
                                       (/ (- ry) k1)))
                     (set! changed? #t)))])))
          eqns)
        (if changed?
            (pass)
            known)))))

(let* ([input (call-with-input-file
                "../input/day7/real"
                (lambda (p)
                  (let loop ([l (get-line p)]
                             [acc '()])
                    (if (eof-object? l)
                        (reverse acc)
                        (loop (get-line p) (cons l acc))))))]
       [instructions (map make-instruction input)]
       [equations (map instruction->eqn instructions)]
       [known (solve equations)])
  (let ([SHOVEL (resolve "SHOVEL" known)]
        [X      (resolve "X" known)])
    (format #t "part 1: (~A,~A)~%" (x SHOVEL) (y SHOVEL))
    (format #t "part 2: (~A,~A)~%" (x X) (y X))))
