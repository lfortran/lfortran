! A SAVE statement without a list also applies to the variables that the
! implicit typing rules declare in the execution part.
module implicit_typing_31_m
contains
subroutine in_module(k, n)
    integer, intent(in) :: k
    integer, intent(out) :: n
    save
    if (k == 1) nmod = 40
    nmod = nmod + 1
    n = nmod
end subroutine

subroutine recursive_host(k)
    integer, intent(in) :: k
    save
    if (k == 1) nhost = 7
    if (nhost /= 7) error stop
    call descend(4)
    if (nhost /= 7) error stop
contains
    recursive subroutine descend(n)
        ! The SAVE statement of the host does not apply here: each instance
        ! has its own mine.
        integer, intent(in) :: n
        mine = n
        if (n > 1) call descend(n - 1)
        if (mine /= n) error stop
    end subroutine
end subroutine

recursive function plain(k) result(r)
    integer, intent(in) :: k
    integer :: r
    r = k
    if (k > 0) r = in_constructor(k)
end function

recursive function in_constructor(k) result(r)
    ! The variable mq has the implied DO as its scope: it is not saved, and
    ! each instance has its own.
    integer, intent(in) :: k
    integer :: r
    save
    r = sum([(plain(k - 1) + mq, mq = 1, 3)])
end function
end module

program implicit_typing_31
    use implicit_typing_31_m
    implicit none
    integer :: i, n
    integer, external :: accumulate
    do i = 1, 4
        call reenter(i)
        call clobber(i)
        if (accumulate(i) /= 100 + i) error stop
        call clobber(i)
        call entry_one(i)
        call clobber(i)
        call entry_two(i)
        call clobber(i)
        call in_module(i, n)
        if (n /= 40 + i) error stop
        call clobber(i)
        call recursive_host(i)
        call clobber(i)
    end do
    if (plain(1) /= 6) error stop
    if (plain(2) /= 24) error stop
    if (plain(3) /= 78) error stop
    print *, "ok"
end program

subroutine reenter(k)
    implicit real(8) (a-h, o-z)
    dimension y(5)
    character(len=2) text
    save
    data ndata /5/, text /"42"/
    half(t) = t/scale
    if (k > 1) go to 20
    neq = 24
    eps = 0.5d0
    scale = 2
    do ii = 1, 5
        y(ii) = 7
    end do
    read (text, *) nread
20  if (neq /= 24) error stop
    if (abs(eps - 0.5d0) > 1d-15) error stop
    if (abs(half(3d0) - 1.5d0) > 1d-15) error stop
    if (ii /= 6) error stop
    if (nread /= 42) error stop
    if (ndata /= 5) error stop
    if (any(abs(y - 7) > 1d-15)) error stop
    if (text /= "42") error stop
end subroutine

integer function accumulate(k)
    save
    if (k == 1) ntotal = 100
    ntotal = ntotal + 1
    accumulate = ntotal
end function

subroutine entry_one(k)
    save
    if (k == 1) nentry = 10
    nentry = nentry + 1
    if (nentry /= 9 + 2*k) error stop
    return
entry entry_two(k)
    nentry = nentry + 1
    if (nentry /= 10 + 2*k) error stop
end subroutine

! Overwrites the stack that the calls above used.
subroutine clobber(k)
    implicit none
    integer, intent(in) :: k
    integer :: a(1000), i
    do i = 1, size(a)
        a(i) = -i*k
    end do
    if (sum(a) > 0) print *, a
end subroutine
