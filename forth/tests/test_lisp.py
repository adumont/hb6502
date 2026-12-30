"""Tests for the Lisp in lisp.f, talking to its REPL like a user would."""

import pytest

from .helpers import ForthTestVM

PRELUDE = """
(defun deep (n) (if (= n 0) 0 (+ 1 (deep (- n 1)))))
(defun loop (n) (if (= n 0) 'done (loop (- n 1))))
(defun range (a b) (if (> a b) nil (cons a (range (+ a 1) b))))
(defun sum (l) (let ((s 0)) (while l (setq s (+ s (car l))) (setq l (cdr l))) s))
"""


class Repl(ForthTestVM):
    """Runs the ROM from reset, replacing the getc and putc routines."""

    def __init__(self):
        super().__init__()
        self.getc = self.symbols["getc"]
        self.putc = self.symbols["putc"]
        self.send("")

    def send(self, text, max_steps=6_000_000):
        """Type text, return what's printed until it waits for more input."""
        mpu = self.mpu
        keys = iter(text.encode())
        out = []
        for _ in range(max_steps):
            if mpu.pc == self.getc:
                key = next(keys, None)
                if key is None:
                    return "".join(out).replace("\r", "")
                mpu.a = key
                mpu.inst_0x60()  # RTS
            elif mpu.pc == self.putc:
                out.append(chr(mpu.a))
                mpu.inst_0x60()  # RTS
            else:
                mpu.step()
        msg = f"No answer to {text!r}. Output: {''.join(out)!r}"
        raise RuntimeError(msg)

    def ev(self, expr):
        """Evaluate one expression, return the printed result."""
        out = self.send(expr + "\n")
        assert out.startswith(expr + "\n")
        assert out.endswith("\n> ")
        return out[len(expr) + 1 : -3]


def start():
    vm = Repl()
    assert vm.send("LISP\n").endswith("> ")
    for line in PRELUDE.strip().splitlines():
        assert not vm.ev(line).startswith("?")
    return vm


@pytest.fixture(scope="module")
def lisp():
    return start()


@pytest.mark.parametrize(
    ("expr", "result"),
    [
        # reader and printer
        ("42", "42"),
        ("-7", "-7"),
        ("16383", "16383"),
        ("-16384", "-16384"),
        ("$FF", "255"),
        ("%101", "5"),
        ("nil", "nil"),
        ("()", "nil"),
        ("t", "t"),
        ("'BAD", "BAD"),
        ("'1+", "1+"),
        ("'-", "-"),
        ("'(a b (c . d) . e)", "(a b (c . d) . e)"),
        ("'(a . (b c))", "(a b c)"),
        ("(car '(1 2)) ; comment", "1"),
        ('"hello (world)"', "hello (world)"),
        # arithmetic
        ("(+ 1 2 3 4)", "10"),
        ("(- 5)", "-5"),
        ("(- 10 1 2)", "7"),
        ("(* -3 7)", "-21"),
        ("(/ -7 2)", "-3"),
        ("(mod -7 2)", "-1"),
        ("(< -16000 16000)", "t"),
        ("(list (> 1 2) (<= 2 2) (>= 1 2) (= 3 3))", "(nil t nil t)"),
        ("(list (logand 12 10) (logior 12 10) (logxor 12 10))", "(8 14 6)"),
        # lists
        ("(cons 1 '(2 3))", "(1 2 3)"),
        ("(car nil)", "nil"),
        ("(cdr nil)", "nil"),
        ("(reverse '(1 2 3))", "(3 2 1)"),
        ("(length '(1 2 3))", "3"),
        ("(rplaca (list 1 2) 9)", "(9 2)"),
        ("(rplacd (list 1 2) 9)", "(1 . 9)"),
        ("(list (atom 'a) (atom '(a)) (consp '(a)) (consp car))", "(t nil t nil)"),
        ("(list (symbolp 'a) (symbolp nil) (symbolp 1))", "(t t nil)"),
        ("(list (numberp 1) (numberp 'a) (null nil) (eq 'a 'a))", "(t nil t t)"),
        # special forms
        ("(if nil 1 2 3)", "3"),
        ("(if nil 1)", "nil"),
        ("(cond ((= 1 2) 'a) (3))", "3"),
        ("(cond ((= 1 1) 'x 'y) (t 'z))", "y"),
        ("(cond (nil 1))", "nil"),
        ("(list (and 1 2) (and nil 2) (or nil 3) (or nil nil))", "(2 nil 3 nil)"),
        ("(let ((x 1)) (let ((x 2) (y x)) (list x y)))", "(2 1)"),
        ("(progn 1 2 3)", "3"),
        # functions
        ("((lambda (a . rest) (list a rest)) 1 2 3)", "(1 (2 3))"),
        ("((lambda all all) 1 2)", "(1 2)"),
        ("((lambda (a b) (list a b)) 1)", "(1 nil)"),
        ("(((lambda (x) (lambda (y) (+ x y))) 3) 4)", "7"),
        ("(let ((n 10)) (mapcar (lambda (x) (+ x n)) '(1 2 3)))", "(11 12 13)"),
        ("(mapcar car '((1 2) (3 4)))", "(1 3)"),
        ("(apply + '(1 2 3))", "6"),
        ("(apply cons '(1 2))", "(1 . 2)"),
        ("(apply (lambda (a b) (- a b)) '(5 3))", "2"),
        ("(eval '(+ 1 2))", "3"),
        ("(list 1 car (lambda (x) x))", "(1 #<builtin> #<lambda>)"),
        # memory and Forth
        ("(progn (poke $3FF0 170) (peek $3FF0))", "170"),
        ("(forth '+ 60 7)", "67"),
        ("(forth '2DUP 5 6)", "6"),
        ("(forth 'EMIT 65)", "Anil"),
        # errors
        ("unknown", "? unbound: unknown"),
        ("(1 2)", "? not a function: 1"),
        ("(car 5)", "? not a list: 5"),
        ("(rplaca nil 1)", "? not a pair: nil"),
        ("(+ 'a 1)", "? not a number: a"),
        ("(+ 1 'a)", "? not a number: a"),
        ("(/ 1 0)", "? division by zero"),
        ("(define 5 6)", "? not a symbol: 5"),
        ("(forth 'NOPE)", "? not a Forth word: NOPE"),
        ("(forth 'DROP)", "? Forth stack underflow"),
    ],
)
def test_eval(lisp, expr, result):
    assert lisp.ev(expr) == result


def test_define(lisp):
    assert lisp.ev("(define (fact n) (if (< n 2) 1 (* n (fact (- n 1)))))") == "fact"
    assert lisp.ev("(fact 7)") == "5040"


def test_closure_state(lisp):
    lisp.ev("(define next (let ((n 0)) (lambda () (setq n (+ n 1)))))")
    assert [lisp.ev("(next)") for _ in range(3)] == ["1", "2", "3"]


def test_macro(lisp):
    lisp.ev("(defmacro unless (c . body) (list 'if c nil (cons 'progn body)))")
    assert lisp.ev("(unless nil 1 2)") == "2"
    assert lisp.ev("(unless t (car 5))") == "nil"
    assert lisp.ev("unless") == "#<macro>"


def test_multiline(lisp):
    assert lisp.send("(list 1 ; one\n 2)\n").endswith("\n(1 2)\n> ")


def test_recursion(lisp):
    assert lisp.ev("(deep 150)") == "150"
    assert lisp.ev("(deep 300)") == "? stack overflow"
    # tail calls don't use any stack
    assert lisp.ev("(loop 300)") == "done"


def test_gc(lisp):
    lisp.ev("(define l (range 1 100))")
    lisp.ev("(define r nil)")
    lisp.ev("(define i 0)")
    room = int(lisp.ev("(room)"))
    lisp.ev(
        "(while (< i 4) (setq i (+ i 1))"
        " (setq r (reverse (mapcar (lambda (x) (+ x i)) l))))"
    )
    assert lisp.ev("(sum r)") == str(5050 + 400)
    assert lisp.ev("(sum l)") == "5050"
    lisp.ev("(setq r nil)")
    assert abs(int(lisp.ev("(room)")) - room) < 20
    assert lisp.ev("(while t (setq r (list 1 2 3 4 5 6 7 8 r)))") == "? out of memory"
    lisp.ev("(setq r nil)")
    assert abs(int(lisp.ev("(room)")) - room) < 20
    assert lisp.ev("(sum l)") == "5050"


def check_heap(lisp):
    """Broken builtins or lists mean that pairs in use were given away."""
    assert lisp.ev("(if (cond ((and 1 (or nil 2)) 3)) '(a b) 5)") == "(a b)"
    assert lisp.ev("(cons 1 (cons 2 '(3)))") == "(1 2 3)"
    assert lisp.ev("(sum l)") == "210"


def test_stack_overflow_spares_marks():
    # The nesting changes which words are running when the stack gets full
    vm = start()
    vm.ev("(define l (range 1 20))")
    vm.ev("(define (f) (+ (f) 1))")
    expr = "(f)"
    for wrap in ("(car %s)", "(and %s nil)", "(let ((a %s)) a)", "(+ 1 2 %s)") * 2:
        expr = wrap % expr
        assert vm.ev(f"(progn (room) {expr})") == "? stack overflow"
        check_heap(vm)


def test_stack_overflow_inside_gc():
    vm = start()
    churn = "(while (< i %d) (list 1 2 3 4 5 6 7 8) (setq i (+ i 1)))"
    vm.ev("(define (f n) (if (= n 0) (room) (+ 1 (f (- n 1)))))")
    vm.ev("(define i 0)")
    vm.ev(churn % 170)
    vm.ev("(define l (range 1 20))")  # far into the heap
    vm.ev("(define nest nil)")  # it needs a lot of stack to be marked
    vm.ev("(while (< i 230) (setq nest (cons nest nil)) (setq i (+ i 1)))")
    vm.ev("(room)")
    assert vm.ev("(f 182)") == "? stack overflow"
    vm.ev("(setq i 0)")
    vm.ev(churn % 180)
    check_heap(vm)


def test_bye():
    vm = Repl()
    vm.send("1234 LISP\n")
    vm.ev("(define a 5)")
    # back in Forth, with its stack and base as they were
    assert "nil" in vm.send("(bye)\n")
    assert "1234" in vm.send(".\n")
    # and everything is still there when we return
    vm.send("LISP\n")
    assert vm.ev("a") == "5"
