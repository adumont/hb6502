LISP
; Demo for the Lisp in lisp.f. Load it with:
;   make forth-emu.bin FPPFLAGS=-DBOOTSTRAP_LISP
;   uv run py65forth.py -r forth-emu.bin -l programs/demo.lisp

(defun append (a b)
  (if a (cons (car a) (append (cdr a) b)) b))

(defun filter (f l)
  (cond ((null l) nil)
        ((f (car l)) (cons (car l) (filter f (cdr l))))
        (t (filter f (cdr l)))))

(defun range (a b)
  (if (> a b) nil (cons a (range (+ a 1) b))))

(defun assoc (k l)
  (cond ((null l) nil)
        ((eq (car (car l)) k) (car l))
        (t (assoc k (cdr l)))))

(defmacro unless (c . body)
  (list 'if c nil (cons 'progn body)))

; Quicksort
(defun sort (l)
  (if (null l) nil
    (let ((p (car l)))
      (append (sort (filter (lambda (x) (< x p)) (cdr l)))
              (cons p (sort (filter (lambda (x) (>= x p)) (cdr l))))))))
(sort '(31 4 15 9 26 5 35 8))

; Prime numbers
(defun sieve (l)
  (if (null l) nil
    (let ((p (car l)))
      (cons p (sieve (filter (lambda (n) (> (mod n p) 0)) (cdr l)))))))
(sieve (range 2 50))

; Towers of Hanoi
(defun hanoi (n a b c)
  (unless (= n 0)
    (hanoi (- n 1) a c b)
    (print (list a '-> b))
    (hanoi (- n 1) c b a)))
(hanoi 3 'a 'b 'c)

; SKI combinators and Church numerals
(define K (lambda (x) (lambda (y) x)))
(define S (lambda (x) (lambda (y) (lambda (z) ((x z) (y z))))))
(define I ((S K) K))
(I 'hello)
(define two (lambda (f) (lambda (x) (f (f x)))))
(define mul (lambda (m) (lambda (n) (lambda (f) (m (n f))))))
(define number (lambda (n) ((n (lambda (x) (+ x 1))) 0)))
(number ((mul two) ((mul two) two)))

; Blink a LED on PA0 of the VIA: (blink 10)
(defun wait (n) (while (> n 0) (setq n (- n 1))))
(defun blink (n)
  (poke $6003 (logior (peek $6003) 1))
  (while (> n 0)
    (poke $6001 (logxor (peek $6001) 1))
    (wait 50)
    (setq n (- n 1))))
