# LISP

`lisp.f` is a small Lisp written in AlexForth: one namespace, lexical scope, closures, macros, tail calls and a garbage collector. Symbols are case sensitive and the builtin names are lowercase.

## Running it

The quickest way is the [Lisp tab](https://adumont.github.io/hb6502/#lisp) of the live emulator, in your browser.

There are two ways of using it in your own build:

| | How | Free pairs |
|---|---|---|
| In ROM | `make lisp` runs it in the emulator. `make flash FPPFLAGS=-DBOOTSTRAP_LISP` builds the image and flashes it. | 2251 |
| In RAM | `make lisp.f.min`, and send that file to a running AlexForth. No need to flash the EEPROM. | 907 |

Then type `LISP` to enter and `(bye)` to go back to Forth. Everything defined is still there when entering again.

```
ok LISP
AlexForth LISP. Free pairs: 2251
> (define (fact n) (if (< n 2) 1 (* n (fact (- n 1)))))
fact
> (fact 7)
5040
> (bye)
```

See [programs/demo.lisp](../programs/demo.lisp) for more examples to load in the [live emulator](https://adumont.github.io/hb6502/#lisp): quicksort, primes, Hanoi, SKI combinators, Church numerals...

If a program hangs, trigger the NMI (ESC in the emulator) and type `LISP` again.

**Sending files over serial:** nothing is read while an expression is being evaluated, so leave a pause after each one or characters will be lost.

## Language

### Syntax

- Numbers: 15 bits signed, -16384 to 16383. They wrap on overflow. Prefixes `$` (hex), `%` (binary) and `#` (decimal) work as in Forth.
- Symbols: up to 31 chars. `nil` and `()` are the same thing, and mean false. Anything else is true.
- `"some text"` is a quoted symbol with any chars in its name. There is no string type.
- `'x` is `(quote x)`. `;` starts a comment.

### Special forms

| Form | |
|---|---|
| `(quote x)` | |
| `(if c a b...)` | |
| `(cond (c x...)...)` | |
| `(and x...)` `(or x...)` | |
| `(progn x...)` | value of the last one |
| `(while c x...)` | returns `nil` |
| `(let ((a x) (b y)) z...)` | values are evaluated outside of the `let` |
| `(setq a x)` | sets the innermost `a`, or the global one |
| `(lambda (a b) x...)` | |
| `(define a x)` `(define (f a b) x...)` | always global. Returns the name |
| `(defun f (a b) x...)` | same as `define` |
| `(defmacro m (a b) x...)` | gets its arguments unevaluated, and its result is evaluated |

Missing arguments are `nil`, extra ones are ignored. `(a . rest)` takes the remaining arguments as a list, and so does a symbol instead of the parameter list.

### Functions

| | |
|---|---|
| Lists | `car` `cdr` `cons` `list` `rplaca` `rplacd` `length` `reverse` |
| Predicates | `eq` `not` `null` `atom` `consp` `symbolp` `numberp` |
| Numbers | `+` `-` `*` `logand` `logior` `logxor` (any number of args), `/` `mod` `=` `<` `>` `<=` `>=` (2 args) |
| Functions | `(mapcar f list)` `(apply f list)` `(eval x)` |
| I/O | `(read)` `(print x)` `(princ x)` (no newline) `(terpri)` |
| Memory | `(peek addr)` `(poke addr byte)`, `$0000` to `$7FFF`, so this includes the VIA and the ACIA |
| Forth | `(forth 'WORD n1 n2...)` runs a Forth word with those numbers on the stack, and returns the top of the stack or `nil` |
| System | `(room)` runs the GC and returns the free pairs, `(bye)` |

`(forth ...)` is the way to extend the Lisp: write a word in Forth, and call it from Lisp.

## Internals

### Values

Every value is a 16-bit cell:

| Cell | |
|---|---|
| bit 0 set | number, in the other 15 bits |
| `0000` | `nil` |
| pointer into the heap | pair: 4 bytes, car and cdr. Aligned to 4 |
| any other pointer | symbol: `[value][link][len][name]` |

From the link on, a symbol looks like the header of a Forth word, so symbols are looked up with `FIND`.

A function is a pair with a small even tag in its car, that tells `EVAL` how to call it: `2` special form, `4` closure, `6` macro, `8` and up builtins, according to their arguments.

Zero page `$00-$03` is kept at 0, so the car and cdr of `nil` are `nil` without checking.

### Memory

```
HERE     symbols, at least 1.5KB. They grow with HERE
SLIM     Lisp stack, 1.5KB
LLIM     32 bytes of margin for the Lisp stack
MBASE    GC marks, 1 byte per pair
HBASE    heap
HEND     256 bytes for Forth local variables
$4000
```

Forth words defined after entering the Lisp share the space with the symbols.

### Lisp stack

The 256 bytes of the 6502 stack are not enough for a recursive `EVAL`. Words defined with `L:` and `;L` move their return address to a stack in RAM, where they also keep their values with `>L` and `L>`. `(+ 1 (f (- n 1)))` takes 8 bytes per level, so it can recurse some 180 levels deep. Tail calls take none.

Only `L:` words check that there's room left, when they are entered. `>L` doesn't, to be faster, so a word may write a few bytes past `LLIM` before the overflow is detected. That's what the margin is for: a word can push up to 16 cells between one `L:` word and the next.

`LP`, the pointer to this stack, and the two allocation pointers are at `$04-$09` in zero page. That's the far end of the data stack, which never gets that deep.

### Garbage collection

Mark and lazy sweep. `MARK` marks what can be reached from the symbols, the Lisp stack, the data stack and the current environment. There's no sweep: `NEWCELL` goes through the heap skipping the marked pairs. It takes between 0.1 and 0.3 seconds at 1.8432MHz.

Only pairs are in the heap, so the return addresses and execution tokens found on the stacks are ignored.

**When writing new words in Forth:** any pair in use must be on the data stack or on the Lisp stack when calling `CONS` or `EVAL`, never on the return stack. And `EVAL` changes `ENV`, use `EVK` to preserve it.

### Speed

`EVATOM` (variables lookup), `FN>`, `MARK`, `NEWCELL` and the stack words are in machine code. The rest is Forth. In the emulator, counting cycles at 1.8432MHz, `(fact 7)` takes 0.14 seconds.
