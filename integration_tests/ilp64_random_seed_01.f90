! RANDOM_SEED with arguments of an 8-byte default integer kind
program ilp64_random_seed_01
    implicit none
    integer :: n, i
    integer, allocatable :: saved(:), again(:)
    real(8) :: first(4), second(4)

    if (kind(n) /= 8) error stop 1
    n = -1
    call random_seed(size=n)
    if (n < 1 .or. n > 1000) error stop 2

    ! A stored seed repeats the sequence
    allocate(saved(n), again(n))
    saved = [(37 * i + 11, i = 1, n)]
    call random_seed(put=saved)
    call random_number(first)
    call random_seed(put=saved)
    call random_number(second)
    if (any(first /= second)) error stop 3
    if (all(first == first(1))) error stop 4

    ! GET returns values that PUT takes, also for an array larger than the seed
    call random_seed(put=saved)
    call random_seed(get=again)
    call random_seed(put=again)
    call larger(n + 5)

    deallocate(saved, again)

contains

    subroutine larger(m)
        integer, intent(in) :: m
        integer :: seed(m)
        real(8) :: x, y
        seed = 0
        call random_seed(get=seed)
        if (all(seed == 0)) error stop 5
        if (any(abs(seed) > 2_8**32)) error stop 6
        call random_seed(put=seed)
        call random_number(x)
        call random_seed(put=seed)
        call random_number(y)
        if (x /= y) error stop 7
    end subroutine

end program
