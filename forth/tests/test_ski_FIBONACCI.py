import pytest

# Words that leave each Church numeral on the stack
NUMERALS = {
    0: ["ZERO"],
    1: ["ONE"],
    2: ["TWO"],
    3: ["THREE"],
    4: ["FOUR"],
}


def run(vm, n, *function):
    words = ["CN", *NUMERALS[n], *function, ")))"]
    vm.execute_thread([vm.lookup(w) for w in words], timeout=2_000_000)
    assert vm.stack_depth() == 1
    return vm.tos()


@pytest.mark.parametrize(("n", "expected"), [(0, 1), (1, 1), (2, 2), (3, 3), (4, 5)])
def test_SKI_FIBONACCI(vm, n, expected):
    assert run(vm, n, "FIBONACCI") == expected
