# The Y Combinator in AlexForth's SKI Calculus

How recursion works with the combinators of [`ski.f`](../ski.f), and why the
textbook definitions need a small change to run on an eager evaluator.

You can try the examples in the [SKI tab](https://adumont.github.io/hb6502/#ski) of the live emulator. To run
them in your own ROM, build with the SKI words enabled (from `forth/`):

```sh
make run FPPFLAGS="-DBOOTSTRAP_SKI -DBOOTSTRAP_TEST_SKI"
```

## Calling convention

`)` applies the function on top of the stack to the argument below it, so
arguments come first, in reverse order:

| Forth         | Meaning     |
| ------------- | ----------- |
| `x f )`       | `f x`       |
| `y x f ))`    | `f x y`     |
| `z y x f )))` | `f x y z`   |

`CN` pushes `0 INCR`. A Church numeral `n` applied to them gives a regular
integer: `CN THREE )) .` prints `0003`.

A function that returns a numeral needs **one more** application, to pass it its
own argument: `CN THREE FACTORIAL ))) .`. With only `))`, the result would be
`(n! INCR)`, still waiting for the `0`.

## What Y does

```
Y f = g    where    g arg = f g arg
```

Y provides only the loop. The functional `f` receives itself as its first
argument, and must provide the base case.

## `)` is eager

`)` runs the function immediately, and its argument has already been computed.
This has two consequences.

### 1. The textbook Y loops forever

`Y = λf. (λx. f (x x)) (λx. f (x x))` has to compute `x x` before calling `f`,
which requires computing `x x` again, and so on. This is a limitation of that
formula, not of S, K and I. There are two ways out, and `ski.f` has both.

**`Y`, built in Forth.** It compiles a word that contains its own address:

```forth
:NONAME ( f -- g_xt )
  HERE DUP ENTER,
  COMPILE LIT SWAP ,   \ compile self xt as literal
  COMPILE LIT SWAP ,   \ compile f as literal
  COMPILE EXEC         \ f(g)
  COMPILE EXEC         \ f(g)(arg)
  COMPILE EXIT
; CONSTANT Y
```

`HERE` is read before `ENTER,`, so it is the address of the new word:

| Offset | Content    | Meaning                        |
| ------ | ---------- | ------------------------------ |
| +0     | `JMP COLON`| start of threaded code (3 bytes) |
| +3     | `LIT g`    | its own address                |
| +7     | `LIT f`    | `f`, captured by `Y`           |
| +11    | `EXEC`     | `f g`                          |
| +13    | `EXEC`     | `f g arg`                      |
| +15    | `EXIT`     |                                |

**`Z`, in pure S, K, I.** It delays the self application until an argument
arrives:

```
DELAY = λf.λm.λx. f m x
Z     = λf. (λx. f (DELAY x x)) (λx. f (DELAY x x))
```

`DELAY x x` is `λv. x x v`: it behaves like `x x`, but building it doesn't
compute `x x`.

`Y` and `Z` are interchangeable. `Z` uses a bit more RAM.

### 2. Both branches of a conditional are computed

Booleans are functions that select one of two arguments, and both have already
been computed by then. So this never ends, because it computes the recursive
call even when `n` is zero:

```
FACT = λf.λn. IS0 n ONE (MUL n (f (PRED n)))
```

The solution is to select between two *functions*, and then apply the selected
one to `n`:

```
FACT = λf.λn. IS0 n (K ONE) (λz. MUL z (f (PRED z))) n
```

- If `n` is zero, `K ONE` ignores `n` and returns `ONE`.
- Otherwise the second function runs, and only then is `f` called.

## Factorial

```forth
FACT_FN Y ) CONSTANT FACTORIAL

CN THREE FACTORIAL ))) .            \ 0006
CN FOUR FACTORIAL ))) .             \ 0018  (24)
CN THREE TWO ADD )) FACTORIAL ))) . \ 0078  (120)
CN FOUR FACT_FN Z ) ))) .           \ 0018, using Z
```

## Fibonacci

With F0 = F1 = 1. As `PRED ZERO` is `ZERO`, testing `PRED n` covers both base
cases with a single `IS0`:

```
FIB = λf.λn. (λm. IS0 m (K ONE) (λz. ADD (f z) (f (PRED z))) m) (PRED n)
```

```forth
CN FOUR FIBONACCI ))) .             \ 0005
```

## Writing your own functional

1. Write it as `λf.λn. test n (base) (λz. ... f ...) n`, where both branches are
   functions.
2. Convert it to S, K, I by removing the variables, innermost first:

   | Expression                  | Becomes                 |
   | --------------------------- | ----------------------- |
   | `λx. x`                     | `I`                     |
   | `λx. M`, with no `x` in `M` | `K M`                   |
   | `λx. M x`, with no `x` in `M` | `M`                   |
   | `λx. M N`                   | `S (λx. M) (λx. N)`     |

   Careful with rules 2 and 3 when evaluating eagerly: `M` is computed right
   away. Don't use them if `M` contains a recursive call that has to wait.
3. Write it in postfix: `f x` becomes `x f )`.
4. Keep source lines **under 128 characters**. That's the size of the input
   buffer, and a longer line hangs the cross-compilation.

## Limits

Every partial application of `S` or `K` compiles a new word at `HERE`, so RAM is
the limit. There are about 15 KB free in the emulator. Measured with `Y`,
starting with empty RAM:

| Calculation     | RAM used    | Clock cycles |
| --------------- | ----------- | ------------ |
| `FACTORIAL` 3   | 4 KB        | 0.6 M        |
| `FACTORIAL` 5   | 8.7 KB      | 1.6 M        |
| `FACTORIAL` 6   | 11.7 KB     | 4.2 M        |
| `FACTORIAL` 7   | 15.2 KB     | 20.4 M       |
| `FIBONACCI` 4   | 11.2 KB     | 1.6 M        |
| `FIBONACCI` 5   | doesn't fit |              |

Run `GC` between calculations to free the RAM, and `FREE` to see how much is
left. `GC` also forgets any word you have defined.
