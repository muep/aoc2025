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

(define (part1-invalid-product-id? n)
  (let* ((s (number->string n))
         (len (string-length s)))
    (if (equal? 0 (modulo len 2))
        (let ((half-len (/ len 2)))
          (equal? (substring s 0 half-len)
                  (substring s half-len len)))
        #f)))

(define (string-mul s n)
  (let loop ((remaining n)
             (acc '()))
    (if (equal? 0 remaining) (apply string-append acc)
        (loop (- remaining 1) (cons s acc)))))

(define (divisors n)
  (let ((top (floor (/ n 2))))
    (let loop ((acc '())
               (cur 1))
      (if (< top cur)
          acc
          (loop
           (if (equal? 0 (modulo n cur))
               (cons cur acc)
               acc)
           (+ 1 cur))))))

(define (exists? pred coll)
  (cond
   ((null? coll) #f)
   ((pred (car coll)) #t)
   (else (exists? pred (cdr coll)))))

(define (part2-invalid-product-id? n)
  (let* ((s (number->string n))
         (len (string-length s))
         (len-divisors (divisors len)))
    (exists?
     (lambda (repeated-seq-len)
       (let ((seq-count (/ len repeated-seq-len)))
         (equal? (string-mul (substring s 0 repeated-seq-len) seq-count)
                 s)))
     len-divisors)))

(define (find-invalid-product-ids invalid-product-id? start end)
  (let loop ((cur start)
             (acc '()))
    (if (< end cur)
        acc
        (loop (+ 1 cur) (if (invalid-product-id? cur) (cons cur acc) acc)))))

(define (part input-port invalid-product-id?)
  (let loop-id-ranges ((sum-of-invalids 0))
    (let ((range (parse-range (read-until-delimeter input-port))))
      (if (equal? '(#f . #f) range)
          sum-of-invalids
          (loop-id-ranges
           (+ sum-of-invalids
              (fold + 0 (find-invalid-product-ids invalid-product-id?
                                                  (car range)
                                                  (cdr range)))))))))

(define (part-1 input-port)
  (part input-port part1-invalid-product-id?))

(define (part-2 input-port)
  (part input-port part2-invalid-product-id?))

(let ((input-path "day-02-full.txt"))
  (let ((f (open-input-file input-path)))
    (display (part-1 f))
    (newline)
    (close-port f))
  (let ((f (open-input-file input-path)))
    (display (part-2 f))
    (newline)
    (close-port f)))
