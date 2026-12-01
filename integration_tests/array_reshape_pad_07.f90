module array_reshape_pad_07_mod
    implicit none
contains
    subroutine assumed_len(a, n, p, expected)
        character(len=*), intent(in) :: a(:), p(:)
        integer, intent(in) :: n
        character(len=2), intent(in) :: expected(6)
        character(len=2) :: r(2,3)
        r = reshape(a(1:n), [2, 3], p)
        if (any(r /= reshape(expected, [2, 3]))) error stop 10
    end subroutine

    subroutine expr_len(m, a, p)
        integer, intent(in) :: m
        character(len=m), intent(in) :: a(:), p(:)
        character(len=3) :: r(2,2)
        r = reshape(a, [2, 2], p)
        if (any(r /= reshape(["abc", "xyz", "uvw", "xyz"], [2, 2]))) error stop 11
    end subroutine
end module

program array_reshape_pad_07
    ! `pad` with a character `source` whose length is known only at run
    ! time (deferred-length, assumed-length or with a run-time length)
    use array_reshape_pad_07_mod
    implicit none
    character(len=2) :: letters(3), box(2,2), c5(5), b3(3,2), fp(2)
    character(len=:), allocatable :: dl(:), dp(:)
    integer :: nums(5), tab(2,2), n

    letters = ["ab", "cd", "ef"]
    box = reshape(letters, [2, 2], ["zz"])
    if (box(2,2) /= "zz") error stop 1

    nums = [4, 5, 6, 7, 8]
    n = 3
    tab = reshape(nums(1:n), [2, 2], [-1])
    if (tab(2,2) /= -1) error stop 2
    tab = reshape(nums(n:2), [2, 2], [-1, -2])
    if (any(tab /= reshape([-1, -2, -1, -2], [2, 2]))) error stop 3

    allocate(character(len=2) :: dl(3))
    dl = ["p1", "p2", "p3"]
    b3 = reshape(dl, [3, 2], ["Q1", "Q2"])
    if (any(b3 /= reshape(["p1", "p2", "p3", "Q1", "Q2", "Q1"], [3, 2]))) error stop 4

    allocate(character(len=2) :: dp(2))
    dp = ["R1", "R2"]
    n = 2
    b3 = reshape(dl(1:n), [3, 2], dp)
    if (any(b3 /= reshape(["p1", "p2", "R1", "R2", "R1", "R2"], [3, 2]))) error stop 5
    fp = dp
    b3 = reshape(dl(n+1:n), [3, 2], fp(n:n))
    if (any(b3 /= "R2")) error stop 6

    c5 = ["a1", "a2", "a3", "a4", "a5"]
    call assumed_len(c5, 3, ["P1", "Q1"], ["a1", "a2", "a3", "P1", "Q1", "P1"])
    call assumed_len(c5, 0, ["P2"], ["P2", "P2", "P2", "P2", "P2", "P2"])
    call assumed_len(c5(2:5), 4, ["P3"], ["a2", "a3", "a4", "a5", "P3", "P3"])

    call expr_len(3, ["abc"], ["xyz", "uvw"])
    print *, "OK"
end program
