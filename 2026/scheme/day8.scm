(use-modules (ice-9 textual-ports))

; N
; N + 1
; N + 1 + 2
; N + 1 + 2 + 3
; N + 1 + 2 + 3 + 4
; N + 1 + 2 + 3 + 4 + 5
; ...
; 
; for some k, 
; N + (k * (k + 1)) / 2 >= start + length

; N = 5
; start = 60
; length = 8

; 5 + (k * (k + 1)) / 2 >= 60 + 8
; 10 + k^2 + k >= 136
; k^2 + k - 126 >= 0

; (-1 + sqrt(1 - (4 * 1 * (-126)))) / 2 * 1
; (-1 + sqrt(505))/ 2
; (-1 + 22.4722050542) / 2
; 21.4722050542 / 2
; 10.7361025271
; ~= 11

; 5 + (k * (k + 1)) / 2 >= 100000000000000 + 60 + 8
; 10 + k^2 + k >= 200000000000136
; k^2 + k -200000000000126 >= 0

; ~= 14142135

; (k * (k - 1)) /2
; 0
; 1
; 3
; 6
; 10
; 15
; ...

;  0: abcde
;  1: abcde[a]
;  2: abcde[a][cb]
;  3: abcde[a][cb][edc]
;  4: abcde[a][cb][edc][caed]
;  5: abcde[a][cb][edc][caed][ebcae]
;  6: abcde[a][cb][edc][caed][ebcae][cdebca]
;  7: abcde[a][cb][edc][caed][ebcae][cdebca][accdebc]
;  8: abcde[a][cb][edc][caed][ebcae][cdebca][accdebc][deaccdeb]
;  9: abcde[a][cb][edc][caed][ebcae][cdebca][accdebc][deaccdeb][bedeaccde]
; 10: abcde[a][cb][edc][caed][ebcae][cdebca][accdebc][deaccdeb][bedeaccde][acbedeaccd]
; 11: abcde[a][cb][edc][caed][ebcae][cdebca][accdebc][deaccdeb][bedeaccde][acbedeaccd][ceacbedeacc]
; ...

(define (step s n)
  (string-append
    s
    (string-reverse (substring s
                               (1- n)
                               (- (* n 2) 1)))))

(define (char-at s i)
  (if (< i (string-length s))
      (string-ref s i)
      ; find the bracket
      (let find-brack ([k 1]
                       [brack-start (string-length s)])
        (if (< i (+ brack-start k))
            (let* ([offset (- i brack-start)]
                   [source (- (* 2 k) 2 offset)])
              (char-at s source))
            (find-brack (1+ k) (+ brack-start k))))))

(let* ([input (call-with-input-file
                "../input/day8/real"
                (lambda (p)
                  (let loop ([l (get-line p)]
                             [acc '()])
                    (if (eof-object? l)
                        (reverse acc)
                        (loop (get-line p) (cons l acc))))))]
       [seed      (string-drop (car input) 6)]
       [start     (string->number (string-drop (cadr input) 16))]
       [big-start (+ 100000000000000 start)]
       [len       (string->number (string-drop (caddr input) 17))])
  ; (format #t "seed=~A, start=~A, len=~A~%" seed start len))
  ; (let loop ([s seed]
  ;            [n 1])
  ;   (if (>= (string-length s)
  ;           (+ start len))
  ;       (begin
  ;         (format #t "finished on step=~A~%" n)
  ;         (substring s (1- start) (1- (+ start len))))
  ;       (loop (step s n) (1+ n)))))
  (let loop ([i 0]
             [acc '()])
    (if (= i len)
        (list->string (reverse acc))
        (loop (1+ i) (cons (char-at seed (+ (1- start) i))
                           acc)))))
