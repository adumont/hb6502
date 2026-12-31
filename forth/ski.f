\ \\\\\\\\\\\\\\\\\\\\\\\ SKI CALCULUS EXTENSION

\ SKI Calculus in AlexForth
\ Tested in AlexForth for 6502
\ (C) 2023 Alexandre Dumont <adumont@gmail.com>
\ SPDX-License-Identifier: GPL-3.0-only

\ ENTER, places a empty header in the dictionary
\ $4C is 6502's JMP
: ENTER, ( -- ) 4C C, COMPILE COLON ;

\ Combinators are Higher Order Functions, meaning
\ they take a function as an Argument and return a function
\ which we will eventually apply later using ")"


\ Application operator
: )   ( xt -- xt ) EXEC  ; \ Apply <=> "Application"

\ Syntactic sugar definitions
: ))  ( xt -- xt ) ) )   ;
: ))) ( xt -- xt ) ) ) ) ;


\ Here we redefine I,
\ no problem we can always use R> in DO LOOPs...

\ Identity Combinator
\ Ix=x    λx.x
:NONAME ; CONSTANT I

\ Constant Combinator, aka Kestrel
\ Kxy=x   λxy.x
:NONAME
  HERE \ leaves the XT of the :NONAME word on the stack
  \ now we compile the :NONAME word
  ENTER,
  COMPILE DROP     \ Drop X
  COMPILE LIT      \ Push Y onto the stack
  SWAP \ put Y back on TOS
  ,  \ store Y into the definition
  COMPILE EXIT
; CONSTANT K

\ Kite Combinator
\ KIxy=y    λxy.y
I K )   CONSTANT   KI

\ Cardinal combinator
\ λfab.fba  Cfab=fba
:NONAME ( f -- CF )
  HERE
  ENTER,
  COMPILE HERE
  COMPILE ENTER,
  COMPILE COMPILE COMPILE LIT
  COMPILE SWAP
  COMPILE ,   \ stores a
  COMPILE COMPILE COMPILE SWAP
  COMPILE COMPILE COMPILE LIT
  COMPILE LIT
  SWAP
  ,
  COMPILE ,
  COMPILE COMPILE COMPILE ))
  COMPILE COMPILE COMPILE EXIT
  COMPILE EXIT
; CONSTANT C

\ S combinator
\ λxyz.xz(yz)  Sxyz = xz(yz)
:NONAME
  HERE
  ENTER,
  COMPILE HERE
  COMPILE ENTER,
  COMPILE SWAP
  COMPILE COMPILE COMPILE DUP
  COMPILE COMPILE COMPILE LIT \ y
  COMPILE , \ y
  COMPILE COMPILE COMPILE )
  COMPILE COMPILE COMPILE SWAP
  COMPILE COMPILE COMPILE LIT
  COMPILE LIT \ x
  SWAP
  , \ store x
  COMPILE ,
  COMPILE COMPILE COMPILE ))
  COMPILE COMPILE COMPILE EXIT
  COMPILE EXIT
; CONSTANT S

\ Hack: we define those two functions so we can check results of boolean operations
:NONAME .( TRUE )  ; CONSTANT .T
:NONAME .( FALSE ) ; CONSTANT .F

: BOOL .F .T ;

\ BOOLEANS
K  CONSTANT T    \ TRUE  λxy.x
KI CONSTANT F    \ FALSE λxy.y

\ Test with:
\ .F .T K  )))  --> TRUE
\ .F .T KI )))  --> FALSE

#ifdef BOOTSTRAP_TEST_SKI

\ Boolean operations
K K ) I S K ) S )) K K ) S )) S K ) S )) S ))
CONSTANT NOT

K I S K ) S )) S ))
CONSTANT AND

I K ) I I S )) K K ) S )) S K ) S )) S ))
CONSTANT OR

K K ) K ) K K ) I K ) K ) I S )) S )) K ) K S K ) S )) S )) S K ) S )) S ))
CONSTANT NAND

K K ) I K ) K ) I S )) S )) K ) I K ) K ) K K ) I S )) S )) K ) K S K )
S )) S )) S K ) S )) S ))
CONSTANT XNOR

\ Church Numerals
KI                  CONSTANT ZERO
I                   CONSTANT ONE
I K S K ) S )) S )) CONSTANT TWO

K K ) F K ) K ) I S )) S ))
CONSTANT IS0

K S K ) S )) S )
CONSTANT SUCC

\ We define the INCR function so we
\ can check results of church numerals operations
' 1+ CONSTANT INCR
: CN 0 INCR ;

TWO SUCC ) CONSTANT THREE
TWO TWO  ) CONSTANT FOUR

K S K ) S )) K ) S ) S K ) S ))
CONSTANT ADD

I K ) K S K ) S )) K K ) S )) S K ) S )) S ))
CONSTANT MUL

#endif

\ --- Y combinator (applicative-order fixed-point) ---
\ Y f = g where g(arg) = f(g)(arg)
\ g-body: docol: LIT <g> LIT <f> EXEC EXEC EXIT
:NONAME ( f -- g_xt )
  HERE DUP ENTER,
  COMPILE LIT SWAP ,   \ compile self xt as literal
  COMPILE LIT SWAP ,   \ compile f as literal
  COMPILE EXEC         \ f(g)
  COMPILE EXEC         \ f(g)(arg)
  COMPILE EXIT
; CONSTANT Y

#ifdef BOOTSTRAP_TEST_SKI
\ Y test words here, we could make some Fibonacci?

K K ) K I S ) K ) S )) S K ) S )) K K ) S )) S K ) S )) S ))
CONSTANT PAIR

\ This time we create the pairs (ZERO,ZERO) and (ONE,TWO)
\ of Church numeral combinators:
ZERO ZERO PAIR  ))  CONSTANT (0,0)
TWO  ONE  PAIR  ))  CONSTANT (1,2)

K K )   CONSTANT  KK

\ First : λp.pK     := SI(KK)	aka CAR
K K ) I S ))  CONSTANT 1ST

\ 2nd : λp.p(KI)  := SI(K(KI))	aka CDR
I K ) K ) I S ))  CONSTANT 2ND

\ (1,2)  1ST ) → ONE

2ND SUCC K ) S )) 2ND PAIR K ) S )) S ))  CONSTANT ALPHA

KK (0,0) K ) ALPHA K ) I S )) S )) S ))  CONSTANT PRED

\ NOTE: keep source lines under 128 chars (input buffer size, MAX_LEN)

\ )  is eager: both branches of IS0 would be computed before choosing one,
\ so a plain  IS0 n ONE (MUL n (f (PRED n)))  recurses forever.
\ Instead we choose between two functions, and then apply the chosen one to n:
\ the recursive calls only happen inside the second one, when n is not ZERO.

\ Factorial functional
\ λf.λn. IS0 n (K ONE) (λz. MUL z (f (PRED z))) n
I K ) PRED K ) K S K ) S )) S )) MUL S ) K ) S )) K K ) S )) ONE K ) K )
IS0 S )) S ) K ) S )) S K ) S )) S ))
CONSTANT FACT_FN

\ CN THREE FACTORIAL ))) . --> 6
FACT_FN Y ) CONSTANT FACTORIAL

\ Fibonacci functional (F0 = F1 = 1). PRED ZERO = ZERO, so testing m = PRED n
\ covers both base cases:
\ λf.λn. (λm. IS0 m (K ONE) (λz. ADD (f z) (f (PRED z))) m) (PRED n)
PRED K ) I K ) PRED K ) K S K ) S )) S )) ADD K ) S ) S K ) S )) S )) K
K ) S )) ONE K ) K ) IS0 S )) S ) K ) S )) S K ) S )) S )) MUL K ) S ))
S ))
CONSTANT FIB_FN

FIB_FN Y ) CONSTANT FIBONACCI

\ Z: the Y combinator in pure S, K, I. The textbook Y loops forever when
\ evaluated eagerly; Z delays the self application until it gets an argument.

\ DELAY = λf.λm.λx. f m x   (f m is not computed until x is given)
I K ) K ) K K ) K S K ) S )) K K ) S )) S K ) S )) S )) S K ) S ) K ) S
)) S K ) S )) S ))
CONSTANT DELAY

\ Z = λf. (λx. f (DELAY x x)) (λx. f (DELAY x x))
I DELAY S )) K ) K S K ) S )) S )) I I S )) K ) S ))
CONSTANT Z

#endif
