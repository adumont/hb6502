import pytest

# Words that leave each Church numeral on the stack
NUMERALS = {
    0: ["ZERO"],
    1: ["ONE"],
    2: ["TWO"],
    3: ["THREE"],
    4: ["FOUR"],
    5: ["TWO", "THREE", "ADD", "))"],
}


def run(vm, n, *function):
    words = ["CN", *NUMERALS[n], *function, ")))"]
    vm.execute_thread([vm.lookup(w) for w in words], timeout=2_000_000)
    assert vm.stack_depth() == 1
    return vm.tos()


@pytest.mark.parametrize(
    ("n", "expected"), [(0, 1), (1, 1), (2, 2), (3, 6), (4, 24), (5, 120)]
)
def test_SKI_FACTORIAL(vm, n, expected):
    assert run(vm, n, "FACTORIAL") == expected


@pytest.mark.parametrize(("n", "expected"), [(0, 0), (1, 0), (2, 1), (5, 4)])
def test_SKI_PRED(vm, n, expected):
    assert run(vm, n, "PRED") == expected


@pytest.mark.parametrize(("n", "expected"), [(0, 1), (3, 6), (5, 120)])
def test_SKI_FACTORIAL_with_pure_SKI_Z(vm, n, expected):
    """Same functional, using Z (Y built from S, K, I only) instead of Y."""
    assert run(vm, n, "FACT_FN", "Z", ")") == expected
