// The three ROMs of the site, and the examples for each one
//
// `start` is typed when the computer boots, and after a break.

export const REPO = "https://github.com/adumont/hb6502/blob/main/forth/";

export const FLAVOURS = {
  forth: {
    name: "Forth",
    about: "Numbers are hexadecimal until you type DEC, and words are case sensitive. WORDS lists them all.",
    doc: ["Forth reference", "README.md#alexforth-language-reference"],
    start: "",
    examples: [
      {
        name: "Hello world",
        code: `.( Hello World!) CR`,
      },
      {
        name: "Sierpinski triangle",
        code: `: ROW 20 0 DO DUP I AND IF SPACE ELSE 2A EMIT THEN LOOP DROP CR ;
: TRIANGLE CR 20 0 DO I ROW LOOP ;
TRIANGLE`,
      },
      {
        name: "Fibonacci",
        code: `: next-fib DUP ROT + ;
: fib DUP IF 0 1 ROT 1 DO next-fib LOOP SWAP ELSE 0 THEN DROP ;
DEC 24 fib . HEX`,
      },
      {
        name: "Factors of a number",
        code: `: FACTORS DUP 1+ 1 DO DUP I MOD 0= IF I . THEN LOOP DROP ;
DEC 360 FACTORS HEX`,
      },
      {
        name: "Decompile a word",
        code: `: SQUARE DUP * ;
SEE SQUARE`,
      },
      {
        name: "Running light",
        code: `6001 CONSTANT PORTA
FF 6003 C! \\ port A drives the LEDs
: WAIT 400 0 DO LOOP ;
: LEFT 7 0 DO DUP PORTA C! WAIT 2* LOOP ;
: RIGHT 7 0 DO DUP PORTA C! WAIT 2/ LOOP ;
: RUN 1 3 0 DO LEFT RIGHT LOOP PORTA C! ;
RUN`,
      },
      {
        name: "Switches and buttons to LEDs",
        endless: true,
        code: `FF 6003 C! \\ port A drives the LEDs
: COPY BEGIN 6000 C@ 6001 C! AGAIN ;
COPY \\ use the switches and buttons. Break stops it`,
      },
      {
        name: "Reaction game",
        endless: true,
        code: `\\ Hit the button under the light. The other 4 LEDs are the score
VARIABLE SCORE VARIABLE SEED VARIABLE SW
FF 6003 C! \\ port A drives the LEDs
\\ Timer 1 sets bit 6 of 600D every millisecond
40 600B C! 31 6004 C! 7 6005 C!
: MS BEGIN 600D C@ 40 AND UNTIL 6004 C@ DROP ;
: BUTTONS 6000 C@ F AND ;
: SWITCHES 6000 C@ F0 AND ;
: MOVED SWITCHES SW @ XOR ;
: SHOW SCORE @ 10 * OR 6001 C! ;
: RANDOM SEED @ 6255 * 3619 + 6008 C@ + SEED ! SEED 1+ C@ ;
: LIGHT 1 RANDOM 3 AND 0 ?DO 2* LOOP ;
: DARK 0 SHOW 12C 0 DO MS LOOP BEGIN BUTTONS 0= UNTIL ;
: TIME 5DC SCORE @ 40 * - ; \\ faster and faster
: WAIT 0 TIME 0 DO MS BUTTONS MOVED OR ?DUP IF NIP LEAVE THEN LOOP ;
: ROUND DARK LIGHT DUP SHOW WAIT = IF 1 SCORE +! THEN ;
: RESTART 0 SCORE ! SWITCHES SW ! ;
: PLAY RESTART BEGIN ROUND MOVED 80 AND IF RESTART THEN
MOVED SCORE @ F = OR UNTIL 0 SHOW
SCORE @ F = IF .( You win! ) THEN .( Score: ) DEC SCORE @ . HEX CR ;
PLAY \\ switch PB7 starts again, the others end the game`,
      },
    ],
  },
  ski: {
    name: "SKI",
    about: "The argument goes first: x f ) applies f to x. Each calculation fills some RAM with new words, and GC frees it.",
    doc: ["SKI and Y combinator guide", "doc/Y-combinator-guide.md"],
    start: "",
    examples: [
      {
        name: "Identity from S and K",
        code: `K K S )) CONSTANT SKK
.F .T T SKK ) )))`,
      },
      {
        name: "Boolean logic",
        code: `.F .T T NOT ) )))
.F .T T F AND )) )))
.F .T T F OR )) )))`,
      },
      {
        name: "Two plus three",
        code: `: SHOW >R CN R> )) . ;
TWO THREE ADD )) SHOW`,
      },
      {
        name: "Three times four",
        code: `: SHOW >R CN R> )) . ;
DEC THREE FOUR MUL )) SHOW HEX`,
      },
      {
        name: "Is it zero?",
        code: `.F .T ZERO IS0 ) )))
.F .T ONE IS0 ) )))`,
      },
      {
        name: "Factorial with Y",
        code: `GC \\ frees the RAM used before
FACT_FN Y ) CONSTANT FACT
DEC
CN THREE FACT ))) .
CN FOUR FACT ))) .
HEX`,
      },
      {
        name: "Fibonacci with Y",
        code: `GC \\ frees the RAM used before
FIB_FN Y ) CONSTANT FIB
CN TWO FIB ))) .
CN THREE FIB ))) .
GC \\ it forgets FIB too
CN FOUR FIB_FN Y ) ))) .`,
      },
      {
        name: "Factorial, only with S, K and I",
        code: `GC \\ Z is Y made of S, K and I
DEC CN FOUR FACT_FN Z ) ))) . HEX`,
      },
    ],
  },
  lisp: {
    name: "Lisp",
    about: "Closures, macros and a garbage collector, all written in Forth. Leave with (bye), and come back with LISP.",
    doc: ["Lisp guide", "doc/lisp.md"],
    start: "LISP\n",
    examples: [
      {
        name: "Factorial",
        code: `(define (fact n)
  (if (< n 2) 1 (* n (fact (- n 1)))))
(fact 7)`,
      },
      {
        name: "A counter closure",
        code: `(define next
  (let ((n 0)) (lambda () (setq n (+ n 1)))))
(list (next) (next) (next))`,
      },
      {
        name: "Prime numbers",
        code: `(defun range (a b)
  (if (> a b) nil (cons a (range (+ a 1) b))))
(defun filter (f l)
  (cond ((null l) nil)
        ((f (car l)) (cons (car l) (filter f (cdr l))))
        (t (filter f (cdr l)))))
(defun sieve (l)
  (if (null l) nil
    (let ((p (car l)))
      (cons p (sieve (filter (lambda (n) (> (mod n p) 0)) (cdr l)))))))
(sieve (range 2 50))`,
      },
      {
        name: "Towers of Hanoi",
        code: `(defun hanoi (n a b c)
  (if (= n 0) nil
    (hanoi (- n 1) a c b)
    (print (list a '-> b))
    (hanoi (- n 1) c b a)))
(hanoi 3 'left 'right 'middle)`,
      },
      {
        name: "SKI, now in Lisp",
        code: `(define K (lambda (x) (lambda (y) x)))
(define S (lambda (x) (lambda (y) (lambda (z) ((x z) (y z))))))
(define I ((S K) K))
(I 'hello)`,
      },
      {
        name: "Count on the LEDs",
        code: `(poke $6003 255) ; port A drives the LEDs
(defun count (n)
  (poke $6001 n)
  (if (< n 64) (count (+ n 1)) n))
(count 0)`,
      },
    ],
  },
};
