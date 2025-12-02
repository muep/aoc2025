(define (split-at-first s d)
  (let ((len (string-length s)))
    (let loop ((n 0))
      (cond
       ((<= len n)
        (cons s ""))
       ((equal? d (string-ref s n))
        (cons (substring s 0 n)
              (substring s (+ 1 n) len)))
       (else (loop (+ n 1)))))))

(define (parse-range s)
  (let* ((pieces (split-at-first s #\-))
         (start (car pieces))
         (end (cdr pieces)))
    (cons (string->number start)
          (string->number end))))

(define (read-until-delimeter input-port)
  (let loop ((buf '()))
    (let ((c (read-char input-port)))
      (if (or (eof-object? c) (equal? c #\,) (equal? c #\newline))
          (list->string (reverse buf))
          (loop (cons c buf))))))

(define (invalid-product-id? n)
  (let* ((s (number->string n))
         (len (string-length s)))
    (if (equal? 0 (modulo len 2))
        (let ((half-len (/ len 2)))
          (equal? (substring s 0 half-len)
                  (substring s half-len len)))
        #f)))

(define (find-invalid-product-ids start end)
  (let loop ((cur start)
             (acc '()))
    (if (< end cur)
        acc
        (loop (+ 1 cur) (if (invalid-product-id? cur) (cons cur acc) acc)))))

(define (part-1 input-port)
  (let loop-id-ranges ((sum-of-invalids 0))
    (let ((range (parse-range (read-until-delimeter input-port))))
      (if (equal? '(#f . #f) range)
          sum-of-invalids
          (loop-id-ranges
           (+ sum-of-invalids
              (fold + 0 (find-invalid-product-ids (car range)
                                                  (cdr range)))))))))

(let ((input-path "day-02.txt"))
  (let ((f (open-input-file input-path)))
    (display (part-1 f))
    (newline)
    (close-port f)))
