\ \\\\\\\\\\\\\\\\\\\\\\\ LISP EXTENSION

\ A small Lisp (Lisp-1, lexical scope, closures, macros, GC) in AlexForth
\ SPDX-License-Identifier: GPL-3.0-only
\ See doc/lisp.md for the language reference and the internals.
\
\ Two ways of using it:
\   make lisp       builds a ROM with the Lisp in it (-DBOOTSTRAP_LISP)
\   make lisp.f.min to be sent to a running AlexForth (compiles into RAM)
\ Then type LISP to enter, (bye) to go back to Forth.

HEX

\ ---------------------------------------------------------------- Values
\ Every Lisp value is one 16-bit cell:
\   xxxxxxxx xxxxxxx1  number, 15 bits signed
\   0000               nil
\   in the heap        pair: 4 bytes, car then cdr, aligned to 4
\   elsewhere, even    symbol: [value][link][len][name...]
\ Functions are pairs whose car is a small even tag:
\   2 special form (tag . xt)       4 closure, 6 macro (tag (params . body) . env)
\   8 A C builtin of 1, 2, 3 args   E builtin that takes the list of its args
\   10 (hex) arithmetic: 2-arg xt, folded over any number of args
\ 2 is also the value of an unbound symbol.
\
\ RAM:  HERE.. symbols | SLIM Lisp stack | MBASE marks | HBASE heap | HEND

#ifdef BOOTSTRAP_LISP
>RAM
#endif

VARIABLE SLIM   \ end of the symbol area = start of the Lisp stack
VARIABLE LLIM   \ end of the Lisp stack (page aligned)
VARIABLE MBASE  \ start of the GC marks, some bytes after LLIM (see LENTER)
VARIABLE HBASE  \ heap start (page aligned)
VARIABLE HEND   \ heap end (page aligned)
VARIABLE MOFF   \ the mark byte of the pair at p is at p/4 + MOFF
VARIABLE LIVE   \ pairs in use, counted by the GC
VARIABLE SYMS   \ last symbol. Same header as Forth words so we can use FIND
VARIABLE ENV    \ current lexical environment: ((sym . val) ...)
VARIABLE RP0    \ return stack level of the REPL, for errors
VARIABLE QF     \ quit flag, set by (bye)
VARIABLE PK     \ pushed back char, 0 if none
VARIABLE TN     \ token length
VARIABLE TB 20 ALLOT    \ token buffer
VARIABLE NILS   \ symbols the interpreter needs to know
VARIABLE TS
VARIABLE QUOTS
VARIABLE DOTS
0 SYMS !        \ 0 = Lisp not initialized yet

#ifdef BOOTSTRAP_LISP
>ROM
#endif

\ ------------------------------------------------------------ Lisp stack
\ The 6502 stack is too small for a recursive EVAL, so recursive words keep
\ their return address (and any value they need later) on a stack in RAM.
\ Zero page: 04 LP (stack pointer), 06 FP (next free pair), 08 MP (its mark).
\ That is the far end of the data stack, which never gets that deep.

: LRESET SLIM @ 4 ! ;

\ Abandon the evaluation, return from REP to the REPL loop
: (ERR) CR LRESET CLS RP0 @ RP! ;
: (OVF) S( ? stack overflow) TYPE (ERR) ;

CODE >L ( x -- )
  B5 C, 02 C,            \ LDA 2,X
  92 C, 04 C,            \ STA (LP)
  A0 C, 01 C,            \ LDY #1
  B5 C, 03 C,            \ LDA 3,X
  91 C, 04 C,            \ STA (LP),Y
  E8 C,                  \ INX
  E8 C,                  \ INX
  E6 C, 04 C,            \ INC LP
  E6 C, 04 C,            \ INC LP
  D0 C, 02 C,            \ BNE *+4
  E6 C, 05 C,            \ INC LP+1
;CODE

CODE L> ( -- x )
  A5 C, 04 C,            \ LDA LP
  D0 C, 02 C,            \ BNE *+4
  C6 C, 05 C,            \ DEC LP+1
  C6 C, 04 C,            \ DEC LP
  C6 C, 04 C,            \ DEC LP
  B2 C, 04 C,            \ LDA (LP)
  95 C, 00 C,            \ STA 0,X
  A0 C, 01 C,            \ LDY #1
  B1 C, 04 C,            \ LDA (LP),Y
  95 C, 01 C,            \ STA 1,X
  CA C,                  \ DEX
  CA C,                  \ DEX
;CODE

\ Moves the return address to the Lisp stack. Runs (OVF) if it's full.
\ >L doesn't check, to be faster: what a word pushes before calling another
\ recursive word (4 cells at most) can go past LLIM. MBASE leaves room for it.
CODE LENTER ( -- )
  A5 C, 05 C,            \ LDA LP+1
  CD C, LLIM 1+ ,        \ CMP LL1
  90 C, 0B C,            \ BCC *+13
  A9 C, ' (OVF) C,       \ LDA #<(OVF)
  85 C, FE C,            \ STA W
  A9 C, ' (OVF) 100 / C, \ LDA #>(OVF)
  85 C, FF C,            \ STA W+1
  6C C, FE C, 00 C,      \ JMP (W)
  68 C,                  \ PLA
  92 C, 04 C,            \ STA (LP)
  A0 C, 01 C,            \ LDY #1
  68 C,                  \ PLA
  91 C, 04 C,            \ STA (LP),Y
  E6 C, 04 C,            \ INC LP
  E6 C, 04 C,            \ INC LP
  D0 C, 02 C,            \ BNE *+4
  E6 C, 05 C,            \ INC LP+1
;CODE

\ EXIT for words that did LENTER
CODE LEXIT ( -- )
  A5 C, 04 C,            \ LDA LP
  D0 C, 02 C,            \ BNE *+4
  C6 C, 05 C,            \ DEC LP+1
  C6 C, 04 C,            \ DEC LP
  C6 C, 04 C,            \ DEC LP
  B2 C, 04 C,            \ LDA (LP)
  85 C, FC C,            \ STA IP
  A0 C, 01 C,            \ LDY #1
  B1 C, 04 C,            \ LDA (LP),Y
  85 C, FD C,            \ STA IP+1
;CODE

: L: : COMPILE LENTER ;                         \ like : for recursive words
: ;L COMPILE LEXIT POSTPONE ; ; IMMEDIATE       \ and its ;

\ EVAL is needed before it can be defined. This jumps to the word whose
\ address will be patched into it, without using any return stack.
CODE EVAL ( x -- v )
  A9 C, 00 C,            \ LDA #0
  85 C, FE C,            \ STA W
  A9 C, 00 C,            \ LDA #0
  85 C, FF C,            \ STA W+1
  6C C, FE C, 00 C,      \ JMP (W)
REVEAL

\ --------------------------------------------------------- Pairs and types

CODE CDR ( p -- cdr ) \ car is just @
  B5 C, 02 C,            \ LDA 2,X
  85 C, FE C,            \ STA W
  B5 C, 03 C,            \ LDA 3,X
  85 C, FF C,            \ STA W+1
  A0 C, 02 C,            \ LDY #2
  B1 C, FE C,            \ LDA (W),Y
  95 C, 02 C,            \ STA 2,X
  C8 C,                  \ INY
  B1 C, FE C,            \ LDA (W),Y
  95 C, 03 C,            \ STA 3,X
;CODE

CODE UNCONS ( p -- cdr car )
  B5 C, 02 C,            \ LDA 2,X
  85 C, FE C,            \ STA W
  B5 C, 03 C,            \ LDA 3,X
  85 C, FF C,            \ STA W+1
  B2 C, FE C,            \ LDA (W)
  95 C, 00 C,            \ STA 0,X
  A0 C, 01 C,            \ LDY #1
  B1 C, FE C,            \ LDA (W),Y
  95 C, 01 C,            \ STA 1,X
  C8 C,                  \ INY
  B1 C, FE C,            \ LDA (W),Y
  95 C, 02 C,            \ STA 2,X
  C8 C,                  \ INY
  B1 C, FE C,            \ LDA (W),Y
  95 C, 03 C,            \ STA 3,X
  CA C,                  \ DEX
  CA C,                  \ DEX
;CODE

CODE CELL? ( x -- f ) \ is it a pointer to a pair (or function)?
  A0 C, 00 C,            \ LDY #0
  B5 C, 02 C,            \ LDA 2,X
  29 C, 03 C,            \ AND #3
  D0 C, 0D C,            \ BNE @N
  B5 C, 03 C,            \ LDA 3,X
  CD C, HBASE 1+ ,       \ cmp HB1
  90 C, 06 C,            \ BCC @N
  CD C, HEND 1+ ,        \ CMP HE1
  B0 C, 01 C,            \ BCS @N
  88 C,                  \ DEY
  94 C, 02 C,            \ @N: STY 2,X
  94 C, 03 C,            \ STY 3,X
;CODE

\ Look a symbol up in an environment, gives its (sym . val) pair
CODE ASSQ ( sym env -- pair/0 )
  B5 C, 02 C,            \ LDA 2,X
  85 C, FE C,            \ STA W
  B5 C, 03 C,            \ LDA 3,X
  85 C, FF C,            \ STA W+1
  A5 C, FE C,            \ @L: LDA W
  05 C, FF C,            \ ORA W+1
  F0 C, 24 C,            \ BEQ @NF
  B2 C, FE C,            \ LDA (W)
  85 C, F8 C,            \ STA G1
  A0 C, 01 C,            \ LDY #1
  B1 C, FE C,            \ LDA (W),Y
  85 C, F9 C,            \ STA G1+1
  B2 C, F8 C,            \ LDA (G1)
  D5 C, 04 C,            \ CMP 4,X
  D0 C, 06 C,            \ BNE @NX
  B1 C, F8 C,            \ LDA (G1),Y
  D5 C, 05 C,            \ CMP 5,X
  F0 C, 12 C,            \ BEQ @F
  C8 C,                  \ @NX: INY
  B1 C, FE C,            \ LDA (W),Y
  48 C,                  \ PHA
  C8 C,                  \ INY
  B1 C, FE C,            \ LDA (W),Y
  85 C, FF C,            \ STA W+1
  68 C,                  \ PLA
  85 C, FE C,            \ STA W
  80 C, D6 C,            \ BRA @L
  64 C, F8 C,            \ @NF: STZ G1
  64 C, F9 C,            \ STZ G1+1
  E8 C,                  \ @F: INX
  E8 C,                  \ INX
  A5 C, F8 C,            \ LDA G1
  95 C, 02 C,            \ STA 2,X
  A5 C, F9 C,            \ LDA G1+1
  95 C, 03 C,            \ STA 3,X
;CODE

: >FIX 2* 1+ ;
: CADR CDR @ ;
: BOOL IF TS @ ELSE 0 THEN ;
: FN? ( x -- f ) \ is it a function? (is its car a tag?)
  DUP CELL? IF @ DUP 1 AND IF DROP 0 ELSE 1 - 10 U< THEN ELSE DROP 0 THEN ;
: PAIR? DUP CELL? IF FN? 0= ELSE DROP 0 THEN ;
: SYM? DUP 1 AND IF DROP 0 ELSE DUP IF CELL? 0= THEN THEN ;

\ --------------------------------------------------------------- Printer

: PRNUM 2/ DUP 0< IF 2D EMIT NEG THEN U. ;
: PRSYM 4 + COUNT TYPE ;

L: PRIN ( x -- )
  RECURSIVE
  DUP 1 AND IF PRNUM LEXIT THEN
  DUP 0= IF DROP S( nil) TYPE LEXIT THEN
  DUP CELL? 0= IF PRSYM LEXIT THEN
  DUP FN? IF
    @ DUP 4 = IF DROP S( #<lambda>) ELSE
    6 = IF S( #<macro>) ELSE S( #<builtin>) THEN THEN TYPE LEXIT
  THEN
  28 EMIT
  BEGIN DUP CDR >L @ PRIN L> DUP PAIR? WHILE SPACE REPEAT
  ?DUP IF S(  . ) TYPE PRIN THEN
  29 EMIT
;L

\ Print an error and the value that caused it, and go back to the REPL
: LERR ( x addr len -- ) LRESET S( ? ) TYPE TYPE S( : ) TYPE PRIN (ERR) ;
: LFAIL ( addr len -- ) S( ? ) TYPE TYPE (ERR) ;

\ ----------------------------------------------- Pairs allocation and GC
\ Mark and lazy sweep: there's no free list and no sweep pass. After marking,
\ NEWCELL just walks the heap skipping the marked pairs.

CODE NEWCELL ( -- p/0 )
  A5 C, 07 C,            \ @L: LDA FP+1
  CD C, HEND 1+ ,        \ CMP HE1
  B0 C, 18 C,            \ BCS @FULL
  B2 C, 08 C,            \ LDA (MP)
  E6 C, 08 C,            \ INC MP
  D0 C, 02 C,            \ BNE *+4
  E6 C, 09 C,            \ INC MP+1
  A8 C,                  \ TAY
  F0 C, 13 C,            \ BEQ @OK
  18 C,                  \ CLC
  A5 C, 06 C,            \ LDA FP
  69 C, 04 C,            \ ADC #4
  85 C, 06 C,            \ STA FP
  90 C, E5 C,            \ BCC @L
  E6 C, 07 C,            \ INC FP+1
  80 C, E1 C,            \ BRA @L
  74 C, 00 C,            \ @FULL: STZ 0,X
  74 C, 01 C,            \ STZ 1,X
  80 C, 13 C,            \ BRA @E
  A5 C, 06 C,            \ @OK: LDA FP
  95 C, 00 C,            \ STA 0,X
  A5 C, 07 C,            \ LDA FP+1
  95 C, 01 C,            \ STA 1,X
  18 C,                  \ CLC
  A5 C, 06 C,            \ LDA FP
  69 C, 04 C,            \ ADC #4
  85 C, 06 C,            \ STA FP
  90 C, 02 C,            \ BCC @E
  E6 C, 07 C,            \ INC FP+1
  CA C,                  \ @E: DEX
  CA C,                  \ DEX
;CODE

\ Mark all we can reach from x, if x is a pair at all. Only pairs live in the
\ heap, so we can pass anything found on the stacks (return addresses, xt...)
CODE MARK ( x -- f ) \ true if we ran out of Lisp stack
  B5 C, 02 C,            \ LDA 2,X
  85 C, FE C,            \ STA W
  B5 C, 03 C,            \ LDA 3,X
  85 C, FF C,            \ STA W+1
  A5 C, 04 C,            \ LDA LP
  85 C, FA C,            \ STA G2
  A5 C, 05 C,            \ LDA LP+1
  85 C, FB C,            \ STA G2+1
  80 C, 20 C,            \ BRA @L
  A5 C, 04 C,            \ @POP: LDA LP
  C5 C, FA C,            \ CMP G2
  D0 C, 06 C,            \ BNE @P2
  A5 C, 05 C,            \ LDA LP+1
  C5 C, FB C,            \ CMP G2+1
  F0 C, 77 C,            \ BEQ @DONE
  A5 C, 04 C,            \ @P2: LDA LP
  D0 C, 02 C,            \ BNE *+4
  C6 C, 05 C,            \ DEC LP+1
  C6 C, 04 C,            \ DEC LP
  C6 C, 04 C,            \ DEC LP
  B2 C, 04 C,            \ LDA (LP)
  85 C, FE C,            \ STA W
  A0 C, 01 C,            \ LDY #1
  B1 C, 04 C,            \ LDA (LP),Y
  85 C, FF C,            \ STA W+1
  A5 C, FE C,            \ @L: LDA W
  29 C, 03 C,            \ AND #3
  D0 C, DA C,            \ BNE @POP
  A5 C, FF C,            \ LDA W+1
  CD C, HBASE 1+ ,       \ cmp HB1
  90 C, D3 C,            \ BCC @POP
  CD C, HEND 1+ ,        \ CMP HE1
  B0 C, CE C,            \ BCS @POP
  4A C,                  \ LSR
  85 C, F9 C,            \ STA G1+1
  A5 C, FE C,            \ LDA W
  6A C,                  \ ROR
  46 C, F9 C,            \ LSR G1+1
  6A C,                  \ ROR
  18 C,                  \ CLC
  6D C, MOFF ,           \ ADC MOFF
  85 C, F8 C,            \ STA G1
  A5 C, F9 C,            \ LDA G1+1
  6D C, MOFF 1+ ,        \ ADC MOFF1
  85 C, F9 C,            \ STA G1+1
  B2 C, F8 C,            \ LDA (G1)
  D0 C, B4 C,            \ BNE @POP
  1A C,                  \ INC A
  92 C, F8 C,            \ STA (G1)
  EE C, LIVE ,           \ INC LIVE
  D0 C, 03 C,            \ BNE *+5
  EE C, LIVE 1+ ,        \ INC LIVE1
  A5 C, 05 C,            \ LDA LP+1
  CD C, LLIM 1+ ,        \ CMP LL1
  B0 C, 21 C,            \ BCS @OVF
  A0 C, 02 C,            \ LDY #2
  B1 C, FE C,            \ LDA (W),Y
  92 C, 04 C,            \ STA (LP)
  C8 C,                  \ INY
  B1 C, FE C,            \ LDA (W),Y
  A0 C, 01 C,            \ LDY #1
  91 C, 04 C,            \ STA (LP),Y
  E6 C, 04 C,            \ INC LP
  E6 C, 04 C,            \ INC LP
  D0 C, 02 C,            \ BNE *+4
  E6 C, 05 C,            \ INC LP+1
  B2 C, FE C,            \ LDA (W)
  48 C,                  \ PHA
  B1 C, FE C,            \ LDA (W),Y
  85 C, FF C,            \ STA W+1
  68 C,                  \ PLA
  85 C, FE C,            \ STA W
  80 C, A1 C,            \ BRA @L
  A9 C, FF C,            \ @OVF: LDA #$FF
  80 C, 02 C,            \ BRA @S
  A9 C, 00 C,            \ @DONE: LDA #0
  95 C, 02 C,            \ @S: STA 2,X
  95 C, 03 C,            \ STA 3,X
;CODE

: MARK! MARK IF (OVF) THEN ;
: MARKS ( end start -- ) BEGIN 2DUP - WHILE DUP @ MARK! 2+ REPEAT 2DROP ;

\ Clear n pages. CMOVE copies downwards, so it drags the 0 along each page
: ERASEP ( addr pages -- )
  0 ?DO DUP FF + 0 SWAP C! DUP 1+ OVER FF CMOVE 100 + LOOP DROP ;

: LGC ( -- )
  \ If we run out of stack while marking, the marks are no good. With the heap
  \ looking full, the next CONS will do the GC again instead of using them
  HEND @ 6 !
  MBASE @ HBASE @ LLIM @ - 100 / 1 - ERASEP     \ up to the last page or less
  HBASE @ 100 - 1 ERASEP                        \ the last page
  0 LIVE !
  SYMS @ BEGIN DUP WHILE DUP 2 - @ MARK! @ REPEAT DROP
  4 @ SLIM @ MARKS
  DTOP 2+ SP@ 2+ MARKS
  ENV @ MARK!
  HBASE @ 6 !  MBASE @ 8 !
;

: CONS ( a b -- p )
  NEWCELL ?DUP 0= IF
    LGC NEWCELL ?DUP 0= IF S( out of memory) LFAIL THEN
  THEN
  DUP >R 2+ ! R@ ! R> ;

: COPY ( list -- list' )
  DUP PAIR? IF
    DUP @ 0 CONS DUP >L >L
    BEGIN CDR DUP PAIR? WHILE DUP @ 0 CONS DUP L> 2+ ! >L REPEAT
    L> 2DROP L>
  THEN ;

\ --------------------------------------------------------------- Symbols

: MKSYM ( addr len -- sym )
  HERE 28 + SLIM @ U< 0= IF S( too many symbols) LFAIL THEN
  HERE >R
  2 ,                   \ unbound
  SYMS @ ,  R@ 2+ SYMS !
  DUP C, HERE OVER ALLOT SWAP CMOVE
  HERE 1 AND ALLOT R> ;

: INTERN ( addr len -- sym )
  2DUP LATEST @ >R SYMS @ LATEST ! FIND R> LATEST !
  ?DUP IF NIP NIP 2 - ELSE MKSYM THEN
  DUP NILS @ = IF DROP 0 THEN ;

\ ---------------------------------------------------------------- Reader

: RC PK @ ?DUP IF 0 PK ! ELSE KEY THEN ;

: SKIP ( -- c ) \ next char, after skipping blanks and ; comments
  BEGIN
    RC
    DUP 3B = IF DROP BEGIN RC DUP D = SWAP A = OR UNTIL 20 THEN
    DUP 21 <
  WHILE DROP REPEAT ;

: DELIM? ( c -- f )
  DUP 21 < IF DROP TRUE EXIT THEN
  DUP 28 = IF DROP TRUE EXIT THEN
  DUP 29 = IF DROP TRUE EXIT THEN
  DUP 27 = IF DROP TRUE EXIT THEN
  DUP 22 = IF DROP TRUE EXIT THEN
  3B = ;

: >TB ( c -- )
  TN @ 1F = IF S( name too long) LFAIL THEN
  TB TN @ + C! 1 TN +! ;

: ATOM ( -- x ) \ token to number or symbol
  0 TB TN @ + C!        \ NUMBER may look one char past the end
  TB C@ 2D = TN @ 1 - AND       ( neg? )
  DUP IF TB 1+ TN @ 1 - ELSE TB TN @ THEN
  OVER C@ 23 - 17 U<            \ a digit, or a # $ % prefix
  IF NUMBER ELSE 2DROP 0 0 THEN  ( neg? n ok? )
  IF SWAP IF NEG THEN >FIX ELSE 2DROP TB TN @ INTERN THEN ;

: RDSTR ( -- sym ) \ a string is a symbol with any char, quoted
  0 TN !
  BEGIN RC DUP 22 = 0= WHILE >TB REPEAT DROP
  TN @ DUP IF DROP TB TN @ INTERN THEN ;

: QUOTED 0 CONS QUOTS @ SWAP CONS ;

L: RD ( -- x )
  RECURSIVE
  SKIP
  BEGIN DUP 29 = WHILE DROP SKIP REPEAT         \ ignore any extra )
  DUP 27 = IF DROP RD QUOTED LEXIT THEN
  DUP 22 = IF DROP RDSTR QUOTED LEXIT THEN
  DUP 28 = IF DROP
    0 0 CONS DUP >L >L          \ dummy head, last pair
    BEGIN SKIP DUP 29 = 0= WHILE
      PK ! RD
      DUP DOTS @ = IF
        DROP RD L> DUP >L 2+ !
      ELSE
        0 CONS DUP L> 2+ ! >L
      THEN
    REPEAT DROP
    L> DROP L> CDR LEXIT
  THEN
  0 TN !
  BEGIN >TB RC DUP DELIM? UNTIL PK !
  ATOM
;L

\ ----------------------------------------------------------- Arithmetic

: NAN ( a b -- ) DUP 1 AND IF DROP THEN S( not a number) LERR ;
: ?NUM ( x -- x ) DUP 1 AND 0= IF NAN THEN ;

CODE ?2NUM ( a b -- a b ) \ runs NAN if any of them isn't a number
  B5 C, 02 C,            \ LDA 2,X
  35 C, 04 C,            \ AND 4,X
  4A C,                  \ LSR
  B0 C, 0B C,            \ BCS *+13
  A9 C, ' NAN C,         \ LDA #<NAN
  85 C, FE C,            \ STA W
  A9 C, ' NAN 100 / C,   \ LDA #>NAN
  85 C, FF C,            \ STA W+1
  6C C, FE C, 00 C,      \ JMP (W)
;CODE

: NUM ?NUM 2/ ;
: 2NUM ?2NUM 2/ SWAP 2/ SWAP ;

: N+ ?2NUM + 1 - ;
: N- ?2NUM - 1+ ;
: N* 2NUM * >FIX ;
: ABS DUP 0< IF NEG THEN ;
: ?DIV 2NUM DUP 0= IF S( division by zero) LFAIL THEN ;
: N/ ?DIV 2DUP XOR >R ABS SWAP ABS SWAP / R> 0< IF NEG THEN >FIX ;
: NMOD ?DIV ABS OVER >R SWAP ABS SWAP MOD R> 0< IF NEG THEN >FIX ;
: N< 2NUM < BOOL ;
: N> SWAP N< ;
: N<= N> 0= BOOL ;
: N>= N< 0= BOOL ;

\ ------------------------------------------------------------- Evaluator
\ EVAL doesn't preserve ENV: who needs it later has to save it.

: UNBOUND S( unbound) LERR ;
: NOTFN S( not a function) LERR ;

\ Evaluate x if it's not a pair: numbers, nil, and symbols, which are looked
\ up in ENV first, and then in their global value
CODE EVATOM ( x -- v true / x 0 )
  B5 C, 02 C,            \ LDA 2,X
  4A C,                  \ LSR
  B0 C, 1E C,            \ BCS @SELF
  B5 C, 02 C,            \ LDA 2,X
  15 C, 03 C,            \ ORA 3,X
  F0 C, 18 C,            \ BEQ @SELF
  B5 C, 02 C,            \ LDA 2,X
  29 C, 03 C,            \ AND #3
  D0 C, 1C C,            \ BNE @SYM
  B5 C, 03 C,            \ LDA 3,X
  CD C, HBASE 1+ ,       \ cmp HB1
  90 C, 15 C,            \ BCC @SYM
  CD C, HEND 1+ ,        \ CMP HE1
  B0 C, 10 C,            \ BCS @SYM
  74 C, 00 C,            \ STZ 0,X
  74 C, 01 C,            \ STZ 1,X
  80 C, 06 C,            \ BRA @END
  A9 C, FF C,            \ @SELF: LDA #$FF
  95 C, 00 C,            \ STA 0,X
  95 C, 01 C,            \ STA 1,X
  CA C,                  \ @END: DEX
  CA C,                  \ DEX
  80 C, 6B C,            \ BRA @OUT
  AD C, ENV ,            \ @SYM: LDA ENV
  85 C, FE C,            \ STA W
  AD C, ENV 1+ ,         \ LDA ENV1
  85 C, FF C,            \ STA W+1
  A5 C, FE C,            \ @L: LDA W
  05 C, FF C,            \ ORA W+1
  F0 C, 30 C,            \ BEQ @GLOB
  B2 C, FE C,            \ LDA (W)
  85 C, F8 C,            \ STA G1
  A0 C, 01 C,            \ LDY #1
  B1 C, FE C,            \ LDA (W),Y
  85 C, F9 C,            \ STA G1+1
  B2 C, F8 C,            \ LDA (G1)
  D5 C, 02 C,            \ CMP 2,X
  D0 C, 06 C,            \ BNE @NX
  B1 C, F8 C,            \ LDA (G1),Y
  D5 C, 03 C,            \ CMP 3,X
  F0 C, 0E C,            \ BEQ @F
  C8 C,                  \ @NX: INY
  B1 C, FE C,            \ LDA (W),Y
  48 C,                  \ PHA
  C8 C,                  \ INY
  B1 C, FE C,            \ LDA (W),Y
  85 C, FF C,            \ STA W+1
  68 C,                  \ PLA
  85 C, FE C,            \ STA W
  80 C, D6 C,            \ BRA @L
  C8 C,                  \ @F: INY
  B1 C, F8 C,            \ LDA (G1),Y
  95 C, 02 C,            \ STA 2,X
  C8 C,                  \ INY
  B1 C, F8 C,            \ LDA (G1),Y
  95 C, 03 C,            \ STA 3,X
  80 C, B6 C,            \ BRA @SELF
  B5 C, 02 C,            \ @GLOB: LDA 2,X
  85 C, FE C,            \ STA W
  B5 C, 03 C,            \ LDA 3,X
  85 C, FF C,            \ STA W+1
  B2 C, FE C,            \ LDA (W)
  C9 C, 02 C,            \ CMP #2
  D0 C, 11 C,            \ BNE @OK
  A0 C, 01 C,            \ LDY #1
  B1 C, FE C,            \ LDA (W),Y
  D0 C, 0B C,            \ BNE @OK
  A9 C, ' UNBOUND C,     \ LDA #<UNBOUND
  85 C, FE C,            \ STA W
  A9 C, ' UNBOUND 100 / C, \ LDA #>UNBOUND
  85 C, FF C,            \ STA W+1
  6C C, FE C, 00 C,      \ JMP (W)
  B2 C, FE C,            \ @OK: LDA (W)
  95 C, 02 C,            \ STA 2,X
  A0 C, 01 C,            \ LDY #1
  B1 C, FE C,            \ LDA (W),Y
  95 C, 03 C,            \ STA 3,X
  80 C, 8B C,            \ BRA @SELF
;CODE

\ Open a function, or run NOTFN if it isn't one
CODE FN> ( f -- payload tag )
  B5 C, 02 C,            \ LDA 2,X
  85 C, FE C,            \ STA W
  29 C, 03 C,            \ AND #3
  D0 C, 33 C,            \ BNE @BAD
  B5 C, 03 C,            \ LDA 3,X
  85 C, FF C,            \ STA W+1
  CD C, HBASE 1+ ,       \ cmp HB1
  90 C, 2A C,            \ BCC @BAD
  CD C, HEND 1+ ,        \ CMP HE1
  B0 C, 25 C,            \ BCS @BAD
  A0 C, 01 C,            \ LDY #1
  B1 C, FE C,            \ LDA (W),Y
  D0 C, 1F C,            \ BNE @BAD
  B2 C, FE C,            \ LDA (W)
  F0 C, 1B C,            \ BEQ @BAD
  4A C,                  \ LSR
  B0 C, 18 C,            \ BCS @BAD
  C9 C, 09 C,            \ CMP #9
  B0 C, 14 C,            \ BCS @BAD
  B2 C, FE C,            \ LDA (W)
  95 C, 00 C,            \ STA 0,X
  74 C, 01 C,            \ STZ 1,X
  C8 C,                  \ INY
  B1 C, FE C,            \ LDA (W),Y
  95 C, 02 C,            \ STA 2,X
  C8 C,                  \ INY
  B1 C, FE C,            \ LDA (W),Y
  95 C, 03 C,            \ STA 3,X
  CA C,                  \ DEX
  CA C,                  \ DEX
  80 C, 0B C,            \ BRA *+13
  A9 C, ' NOTFN C,       \ LDA #<NOTFN
  85 C, FE C,            \ STA W
  A9 C, ' NOTFN 100 / C, \ LDA #>NOTFN
  85 C, FF C,            \ STA W+1
  6C C, FE C, 00 C,      \ JMP (W)
;CODE

\ Evaluate x, preserving ENV and the item below
L: EVK ( a x -- a v )
  EVATOM IF LEXIT THEN
  SWAP >L ENV @ >L EVAL L> ENV ! L> SWAP ;L

L: EVLIS ( args -- vals )
  RECURSIVE
  DUP IF UNCONS EVK >L EVLIS L> SWAP CONS THEN ;L

\ Evaluate a list of forms, returns the last one
L: EVBODY ( forms -- v )
  BEGIN UNCONS OVER WHILE EVK DROP REPEAT NIP EVAL ;L

\ Bind params to vals on top of the closure's env. Reuses the pairs of vals!
\ Missing args are nil, extra ones are dropped.
: BIND \ vals (params.body).env -- body
  DUP CDR SWAP @ DUP CDR >L @   ( vals env params )
  BEGIN DUP CELL? WHILE
    DUP CDR >L @                ( vals env sym )
    2 PICK DUP IF @ THEN CONS   ( vals env pair )
    ROT DUP IF                  ( env pair vals )
      DUP CDR >R DUP >R !       ( env )
      R@ 2+ ! R> R> SWAP        ( vals' env' )
    ELSE
      -ROT SWAP CONS            ( 0 env' )
    THEN
    L>
  REPEAT
  ?DUP IF ROT CONS SWAP CONS ELSE NIP THEN      \ (a b . rest)
  ENV ! L> ;

\ Arithmetic: 1 arg returns it, or its negative for -
: FOLD ( vals xt -- v )
  >L DUP CDR 0= IF
    @ L> ['] N- = IF 1 SWAP N- THEN EXIT
  THEN
  DUP @ SWAP CDR                ( acc vals )
  BEGIN DUP WHILE DUP CDR >L @ L> L> DUP >L SWAP >L EXEC L> REPEAT
  L> 2DROP ;

\ Call a builtin with a list of values
: CALLV ( vals xt tag -- v )
  DUP 10 = IF DROP FOLD EXIT THEN
  SWAP >R
  DUP  8 = IF DROP @ R> EXEC EXIT THEN
  DUP  A = IF DROP DUP @ SWAP CADR R> EXEC EXIT THEN
       C = IF DUP @ SWAP CDR DUP @ SWAP CADR R> EXEC EXIT THEN
  R> EXEC ;

\ What EVAL does for each kind of function: ( args payload -- x k )
\ where k tells EVAL what to do with x:
\   0: it's the value   1: evaluate it   2: evaluate it as a list of forms
\ This way tail calls run in a loop in EVAL and don't use any stack.
\ Calls with 1 or 2 args go straight to the data stack, with no list.
L: DO-CLOSURE >L EVLIS L> BIND 2 ;L
L: DO-MACRO ENV @ >L >L COPY L> BIND EVBODY L> ENV ! 1 ;L
L: DO-1 >L @ EVAL L> EXEC 0 ;L
L: DO-2 >L UNCONS SWAP @ SWAP EVK >L EVAL L> SWAP L> EXEC 0 ;L
L: DO-3 >L EVLIS L> C CALLV 0 ;L
L: DO-LIST >L EVLIS L> EXEC 0 ;L
L: DO-FOLD
  OVER CDR DUP IF CDR 0= THEN IF        \ exactly 2 args, as in DO-2
    >L UNCONS SWAP @ SWAP EVK >L EVAL L> SWAP L> EXEC 0 LEXIT
  THEN
  >L EVLIS L> FOLD 0 ;L

HERE 2 - \ table indexed by tag
' EXEC , ' DO-CLOSURE , ' DO-MACRO , ' DO-1 , ' DO-2 , ' DO-3 ,
' DO-LIST , ' DO-FOLD ,

L: (EVAL) ( x -- v )
  BEGIN
    EVATOM IF LEXIT THEN
    UNCONS EVK                  ( args f )
    FN> [ SWAP LITERAL ] + @ EXEC    ( x k )
    ?DUP 0= IF LEXIT THEN
    1 - IF
      BEGIN UNCONS OVER WHILE EVK DROP REPEAT NIP
    THEN
  AGAIN
;L

' (EVAL) ' EVAL 1+ C!                   \ now EVAL jumps to (EVAL)
' (EVAL) 100 / ' EVAL 5 + C!

L: APPLY ( fn vals -- v )
  SWAP DUP >L FN> L> SWAP      ( vals payload f tag )
  DUP 4 = IF 2DROP >L COPY L> BIND EVBODY LEXIT THEN
  DUP 7 < IF DROP NOTFN THEN
  NIP CALLV
;L

\ --------------------------------------------------------- Special forms

: F-QUOTE @ 0 ;
: F-PROGN 2 ;
\ MKFN: (params.body) tag -- fn
: MKFN SWAP ENV @ CONS CONS ;
: F-LAMBDA 4 MKFN 0 ;

L: F-IF UNCONS EVK IF @ 1 ELSE CDR 2 THEN ;L

L: F-COND ( clauses )
  BEGIN DUP WHILE
    DUP @ @ EVK ?DUP IF         ( clauses v )
      SWAP @ CDR DUP IF NIP 2 ELSE DROP 0 THEN LEXIT
    THEN
    CDR
  REPEAT 0 ;L

L: F-AND BEGIN UNCONS OVER WHILE EVK 0= IF DROP 0 0 LEXIT THEN REPEAT NIP 1 ;L
L: F-OR  BEGIN UNCONS OVER WHILE EVK ?DUP IF NIP 0 LEXIT THEN REPEAT NIP 1 ;L

L: F-WHILE \ (cond.body)
  BEGIN DUP @ EVK WHILE
    DUP >L ENV @ >L CDR EVBODY DROP L> ENV ! L>
  REPEAT DROP 0 0 ;L

L: F-LET \ (((sym x) ...) . body)
  DUP CDR >L @ ENV @            ( binds env' )
  BEGIN OVER WHILE
    >L DUP CDR >L @             ( bind )
    DUP @ SWAP CADR EVK CONS    ( pair )
    L> L> ROT SWAP CONS         ( binds env' )
  REPEAT
  ENV ! DROP L> 2 ;L

: SYM! ( v sym -- sym ) \ set the global value
  DUP SYM? 0= IF S( not a symbol) LERR THEN DUP >R ! R> ;

L: F-SETQ \ (sym x)
  DUP @ SWAP CADR EVK           ( sym v )
  OVER ENV @ ASSQ ?DUP IF ROT DROP OVER SWAP 2+ ! 0 LEXIT THEN
  DUP ROT SYM! DROP 0 ;L

: DEFFN \ ((name.params).body) tag -- sym 0
  >L DUP @ CDR OVER CDR CONS L> MKFN SWAP @ @ SYM! 0 ;

L: F-DEFINE \ (sym x) or ((name.params).body)
  DUP @ CELL? IF 4 DEFFN LEXIT THEN
  DUP @ SWAP CADR EVK SWAP SYM! 0 ;L

: F-DEFUN DUP CDR 4 MKFN SWAP @ SYM! 0 ;
: F-DEFMACRO DUP CDR 6 MKFN SWAP @ SYM! 0 ;

\ ------------------------------------------------------------- Functions

: NOOP ;
: ?PAIR DUP IF DUP CELL? 0= IF S( not a list) LERR THEN THEN ;
: L-CAR ?PAIR DUP IF @ THEN ;
: L-CDR ?PAIR DUP IF CDR THEN ;
: ?CELL DUP CELL? 0= IF S( not a pair) LERR THEN ;
: L-RPLACA OVER ?CELL ! ;
: L-RPLACD OVER ?CELL 2+ ! ;

: L-EQ - 0= BOOL ;
: L-NOT 0= BOOL ;
: L-ATOM PAIR? 0= BOOL ;
: L-CONSP PAIR? BOOL ;
: L-SYMBOLP DUP IF SYM? ELSE NOT THEN BOOL ;
: L-NUMBERP 1 AND BOOL ;

: NREV ( list -- list' ) \ reverse, reusing the pairs
  0 SWAP BEGIN DUP WHILE DUP CDR >R SWAP OVER 2+ ! R> REPEAT DROP ;
: L-REVERSE ?PAIR COPY NREV ;
: L-LENGTH 0 SWAP BEGIN DUP CELL? WHILE SWAP 1+ SWAP CDR REPEAT DROP >FIX ;

L: L-MAPCAR ( f list -- list' )
  0 >L                          \ results, reversed
  BEGIN DUP CELL? WHILE         ( f list )
    OVER >L DUP CDR >L
    @ 0 CONS APPLY              ( v )
    L> L> ROT                   ( rest f v )
    L> CONS >L SWAP
  REPEAT
  2DROP L> NREV ;L

L: L-EVAL 0 ENV ! EVAL ;L

: L-PRINC DUP PRIN ;
: L-PRINT L-PRINC CR ;
: L-TERPRI CR DROP 0 ;
: L-READ DROP RD ;
: L-BYE DROP TRUE QF ! 0 ;
: L-ROOM ( -- free pairs ) DROP LGC HEND @ HBASE @ - 2/ 2/ LIVE @ - >FIX ;

\ Access to the hardware. Addresses are unsigned here: 0 to 7FFF
: L-PEEK ?NUM U2/ C@ >FIX ;
: L-POKE DUP NUM ROT ?NUM U2/ C! ;

: L-AND ?2NUM AND ;
: L-OR ?2NUM OR ;
: L-XOR ?2NUM XOR 1+ ;

\ (forth 'WORD n1 n2 ...) runs any Forth word with some numbers on the stack
\ and returns what it left on top, or nil if nothing
: L-FORTH \ (sym n1 n2 ...) -- v
  DUP @ DUP SYM? 0= IF S( not a symbol) LERR THEN
  DUP 4 + COUNT FIND ?DUP 0= IF S( not a Forth word) LERR THEN
  NIP >CFA >L
  CDR >L 0 0 0 0 L>             \ some padding, in case it takes too many
  DEPTH 5 - >L
  BEGIN DUP WHILE DUP @ NUM SWAP CDR REPEAT DROP
  L> L> SWAP >L EXEC
  DEPTH L> -                    ( ... n )
  DUP 4 < IF S( Forth stack underflow) LFAIL THEN
  4 OVER = IF 0 ELSE OVER >FIX THEN >L
  BEGIN DUP WHILE NIP 1 - REPEAT DROP L> ;

\ -------------------------------------------------------------- Builtins

: B, ( tag -- ) C, ' , WORD DUP C, HERE SWAP DUP ALLOT CMOVE ;

CREATE BUILTINS \ tag, xt, counted name
2 B, F-QUOTE quote      2 B, F-IF if            2 B, F-COND cond
2 B, F-AND and          2 B, F-OR or            2 B, F-WHILE while
2 B, F-PROGN progn      2 B, F-LET let          2 B, F-SETQ setq
2 B, F-LAMBDA lambda    2 B, F-DEFINE define    2 B, F-DEFUN defun
2 B, F-DEFMACRO defmacro
8 B, L-CAR car          8 B, L-CDR cdr          A B, CONS cons
A B, L-RPLACA rplaca    A B, L-RPLACD rplacd    E B, NOOP list
A B, L-EQ eq            8 B, L-NOT not          8 B, L-NOT null
8 B, L-ATOM atom        8 B, L-CONSP consp
8 B, L-SYMBOLP symbolp  8 B, L-NUMBERP numberp
8 B, L-LENGTH length    8 B, L-REVERSE reverse
A B, L-MAPCAR mapcar    A B, APPLY apply        8 B, L-EVAL eval
10 B, N+ +              10 B, N- -              10 B, N* *
A B, N/ /               A B, NMOD mod
A B, L-EQ =             A B, N< <               A B, N> >
A B, N<= <=             A B, N>= >=
10 B, L-AND logand      10 B, L-OR logior       10 B, L-XOR logxor
8 B, L-READ read        8 B, L-PRINT print      8 B, L-PRINC princ
8 B, L-TERPRI terpri    8 B, L-PEEK peek        A B, L-POKE poke
E B, L-FORTH forth      8 B, L-ROOM room        8 B, L-BYE bye
0 C,

\ ------------------------------------------------------------------ REPL

: LINIT ( -- )
  0 0 ! 0 2 !                   \ so that car and cdr of nil are nil
  0 SYMS ! 0 NILS ! 0 ENV !
  HERE 1 AND ALLOT
  HERE 6FF + FF00 AND SLIM !    \ at least 1.5KB for symbols
  SLIM @ 600 + LLIM !           \ 1.5KB of Lisp stack
  BP @ 80 - FF00 AND HEND !     \ leave some room for Forth locals
  LLIM @ 20 + MBASE !
  HEND @ MBASE @ - 140 / 100 *  \ each page of heap needs 40 bytes of marks
  HEND @ SWAP - HBASE !
  MBASE @ HBASE @ 2/ 2/ - MOFF !
  LRESET LGC
  BUILTINS BEGIN DUP C@ ?DUP WHILE      ( entry tag )
    OVER 1+ @ CONS OVER 3 + COUNT MKSYM !
    3 + COUNT +
  REPEAT DROP
  S( t) MKSYM DUP DUP ! TS !
  S( .) MKSYM DOTS !
  S( quote) INTERN QUOTS !
  S( nil) MKSYM NILS !
;

\ Read, eval, print. Errors return from here to the loop in LISP
: REP
  RP@ RP0 ! LRESET 0 ENV !
  S( > ) TYPE RD EVAL PRIN CR ;

: LISP
  BASE C@ >R DEC
  \ not initialized yet, or symbols were lost with FORGET
  SYMS @ DUP 0= HERE ROT U< OR IF
    LINIT S( AlexForth LISP. Free pairs: ) TYPE 0 L-ROOM PRIN CR
  THEN
  0 PK ! 0 QF !
  BEGIN REP QF @ UNTIL
  R> BASE C! ;
