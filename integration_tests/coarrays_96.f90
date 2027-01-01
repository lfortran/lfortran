! Where the reads of coindexed objects go: in a DO WHILE condition, in the
! subscripts of a coindexed assignment target inside a loop; and subscripts
! of a coindexed section are evaluated once.
module coarrays_96_m
    implicit none
    integer :: ncalls = 0
contains
    integer function f(k)
        integer, intent(in) :: k
        ncalls = ncalls + 1
        f = k
    end function

    subroutine scatter(a, idx)
        integer, intent(inout) :: a(:)[*]
        integer, intent(in) :: idx(:)[*]
        integer :: k
        do k = 1, 3
            a(idx(k)[1])[1] = k
        end do
    end subroutine
end module

program coarrays_96
    use coarrays_96_m
    implicit none
    character(len=4) :: c[*]
    integer :: a(10)[*], b(4), k, i, me
    integer, allocatable :: x(:)[:], idx(:)[:]
    me = this_image()

    c = 'aaaa'
    a = 0
    sync all
    k = 0
    do while (c[1] /= 'cccc' .and. all(a(1:2)[1] < 5))
        k = k + 1
        sync all
        if (me == 1) c = repeat(achar(iachar('a') + k), 4)
        sync all
    end do
    if (k /= 2) error stop 1

    allocate(x(3)[*], idx(3)[*])
    idx = [3, 1, 2]
    x = 0
    sync all
    if (me == 1) call scatter(x, idx)
    sync all
    if (me == 1) then
        if (any(x /= [2, 3, 1])) error stop 2
    end if

    a = [(i, i = 1, 10)]
    sync all
    ncalls = 0
    b = a(1:f(4))[1]
    if (any(b /= [1, 2, 3, 4])) error stop 3
    if (ncalls /= 1) error stop 4
    b = a(f(1):f(10):f(3))[1]
    if (any(b /= [1, 4, 7, 10])) error stop 5
    if (ncalls /= 4) error stop 6
    sync all
    if (me == 1) a(f(2):f(5))[1] = -b
    sync all
    if (me == 1) then
        if (ncalls /= 6) error stop 7
        if (any(a(2:5) /= [-1, -4, -7, -10])) error stop 8
    end if
    sync all
    if (me == 1) print *, "ok"
end program
