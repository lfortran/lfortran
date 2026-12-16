! transfer of character dummies (assumed-length, explicit runtime-length,
! deferred-length allocatable) to a character mold with a non-constant size
! (#20704)
program transfer_55
    implicit none
    character(:), allocatable :: dyn

    call test_assumed_len("abc", 3)
    call test_assumed_len("a,b,c", 5)
    call test_assumed_len("hello", 0)
    call test_count_commas("a,b,c", 2)
    call test_count_commas("no_commas", 0)
    call test_count_commas(",,,", 3)
    call test_auto_array("wxyz")
    call test_explicit_len("p,q,r", 5, 2)

    dyn = "x,y,z"
    call test_alloc_dummy(dyn, 5, 2)

    call test_multi_char_mold("abcdef", 3)
    call test_array_mold("a,b,c", 2)
    call test_alloc_target("hello")

    print *, "OK"
contains
    subroutine test_assumed_len(a, k)
        character(*), intent(in) :: a
        integer, intent(in) :: k
        integer :: n
        n = size(transfer(a, "a", k))
        if (n /= k) error stop 1
        n = size(transfer(a, "a", len(a)))
        if (n /= len(a)) error stop 2
    end subroutine

    subroutine test_count_commas(aliases, expected)
        character(*), intent(in) :: aliases
        integer, intent(in) :: expected
        integer :: n
        n = count(transfer(aliases, "a", len(aliases)) == ",")
        if (n /= expected) error stop 3
    end subroutine

    subroutine test_auto_array(a)
        character(*), intent(in) :: a
        character(len=1) :: chars(len(a))
        chars = transfer(a, "a", len(a))
        if (size(chars) /= 4) error stop 4
        if (chars(1) /= "w" .or. chars(2) /= "x" .or. &
            chars(3) /= "y" .or. chars(4) /= "z") error stop 5
    end subroutine

    subroutine test_explicit_len(a, n, expected_commas)
        integer, intent(in) :: n, expected_commas
        character(len=n), intent(in) :: a
        character(len=1) :: chars(n)
        if (size(transfer(a, "a", n)) /= n) error stop 6
        if (count(transfer(a, "a", len(a)) == ",") /= expected_commas) error stop 7
        chars = transfer(a, "a", n)
        if (chars(1) /= "p" .or. chars(2) /= "," .or. chars(5) /= "r") error stop 8
    end subroutine

    subroutine test_alloc_dummy(a, k, expected_commas)
        character(:), allocatable, intent(in) :: a
        integer, intent(in) :: k, expected_commas
        if (size(transfer(a, "a", k)) /= k) error stop 9
        if (count(transfer(a, "a", len(a)) == ",") /= expected_commas) error stop 10
    end subroutine

    subroutine test_multi_char_mold(a, k)
        character(*), intent(in) :: a
        integer, intent(in) :: k
        character(len=2) :: pairs(k)
        if (size(transfer(a, "ab", k)) /= k) error stop 11
        pairs = transfer(a, "ab", k)
        if (pairs(1) /= "ab" .or. pairs(2) /= "cd" .or. pairs(3) /= "ef") error stop 12
    end subroutine

    subroutine test_array_mold(a, expected_commas)
        character(*), intent(in) :: a
        integer, intent(in) :: expected_commas
        if (size(transfer(a, ["a"], len(a))) /= len(a)) error stop 13
        if (count(transfer(a, ["a"], len(a)) == ",") /= expected_commas) error stop 14
    end subroutine

    subroutine test_alloc_target(a)
        character(*), intent(in) :: a
        character(len=1), allocatable :: chars(:)
        allocate(chars(len(a)))
        chars = transfer(a, "a", len(a))
        if (size(chars) /= 5) error stop 15
        if (chars(1) /= "h" .or. chars(5) /= "o") error stop 16
    end subroutine
end program transfer_55
