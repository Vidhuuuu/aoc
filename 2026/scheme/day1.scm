(use-modules (ice-9 textual-ports))

(define (solve)
  (let* ([input (call-with-input-file
                  "../input/day1/real"
                  (lambda (p)
                    (let loop ([line (get-line p)]
                               [acc '()])
                      (if (eof-object? line)
                          (reverse acc)
                          (loop (get-line p) (cons line acc))))))]
         [ids (map string->number input)]
         [freq (make-hash-table)])
    (for-each (lambda (id)
                (hashv-set! freq
                            id
                            (+ 1 (hashv-ref freq id 0))))
              ids)
    ; (hash-for-each (lambda (k v)
    ;                  (format #t "~A -> ~A~%" k v))
    ;                freq)
    (let* ([entries (hash-map->list cons freq)]
           [dsc (map car (sort entries
                               (lambda (a b)
                                 (> (cdr a) (cdr b)))))]
           [asc (map car (sort entries
                               (lambda (a b)
                                 (< (cdr a) (cdr b)))))])
      (format #t "part 1: ~A~%part 2: ~A~%"
              (* (car dsc) (cadr dsc) (caddr dsc))
              (* (car asc) (cadr asc) (caddr asc))))))

(solve)
