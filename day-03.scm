(define (string-find s c start end)
  (let ((end (min end (string-length s))))
    (let loop ((n start))
      (cond
       ((<= end n) #f)
       ((equal? c (string-ref s n)) n)
       (else (loop (+ 1 n)))))))

(define digits (string->list "987654321"))

(define (find-largest-joltage bank sel-size)
  (let ((bank-size (string-length bank)))
    (let collect ((indices '()))
      (let ((digits-remaining (- sel-size (length indices))))
        (if (equal? 0 digits-remaining)

            (string->number (list->string (map (lambda (n) (string-ref bank n))
                                               (reverse indices))))

            (let ((start-from (if (null? indices)
                                  0
                                  (+ 1 (car indices))))
                  (last-possible (- bank-size digits-remaining)))
              (let find-highest ((digits-to-find digits))
                (if (null? digits-to-find) #f
                    (let ((index-of-best-digit (string-find bank
                                                            (car digits-to-find)
                                                            start-from
                                                            (+ 1 last-possible))))
                      (if (number? index-of-best-digit)
                          (collect (cons index-of-best-digit indices))
                          (find-highest (cdr digits-to-find))))))))))))

(define (part input-port sel-size)
  (let loop ((acc 0))
    (let ((line (read-line input-port)))
      (if (eof-object? line)
          acc
          (loop (+ acc (find-largest-joltage line sel-size)))))))

(define (part-1 input-port) (part input-port 2))
(define (part-2 input-port) (part input-port 12))

(let ((input-path "day-03.txt"))
  (let ((f (open-input-file input-path)))
    (display (part-1 f))
    (newline)
    (close-port f))
  (let ((f (open-input-file input-path)))
    (display (part-2 f))
    (newline)
    (close-port f)))
