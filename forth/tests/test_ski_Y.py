import pytest

ANY_VALUE = 0x1234


def run(vm, *words):
    vm.execute_thread([vm.lookup(w) for w in words], timeout=2_000_000)


def test_SKI_Y_K_returns_itself(vm):
    """g = Y K, so g x = K g x = g: the compiled word refers to itself."""
    run(vm, "K", "Y", ")", "DUP", "I", "SWAP", ")")
    assert vm.stack_depth() == 2
    assert vm.tos() == vm.nos()
    assert vm.tos() != vm.lookup("I")


@pytest.mark.parametrize("fixpoint", ["Y", "Z"])
def test_SKI_fixpoint_of_KI_is_identity(vm, fixpoint):
    """KI ignores self, so there is no recursion: g x = KI g x = x."""
    vm.push(ANY_VALUE)
    run(vm, "KI", fixpoint, "))")
    assert vm.stack_depth() == 1
    assert vm.tos() == ANY_VALUE


@pytest.mark.parametrize(
    ("numeral", "expected"), [("ZERO", 1), ("ONE", 1), ("THREE", 3), ("FOUR", 5)]
)
def test_SKI_FIBONACCI_with_pure_SKI_Z(vm, numeral, expected):
    run(vm, "CN", numeral, "FIB_FN", "Z", ")", ")))")
    assert vm.stack_depth() == 1
    assert vm.tos() == expected
