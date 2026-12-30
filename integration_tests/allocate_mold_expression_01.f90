module allocate_mold_expression_01_mod
    implicit none
    type :: maker_t
        integer :: first = 4
    contains
        procedure :: make
    end type
    interface operator(.next.)
        module procedure next
    end interface
contains
    function list(n) result(r)
        integer, intent(in) :: n
        integer :: r(n)
        r = n
    end function

    integer function twice(n)
        integer, intent(in) :: n
        twice = 2*n
    end function

    elemental integer function square(i)
        integer, intent(in) :: i
        square = i*i
    end function

    function make(self, n) result(r)
        class(maker_t), intent(in) :: self
        integer, intent(in) :: n
        integer :: r(n)
        r = self%first
    end function

    function next(i) result(r)
        integer, intent(in) :: i(:)
        integer :: r(size(i))
        r = i + 1
    end function

    ! The mold has a reference to a function of the module
    subroutine mold_with_function(n)
        integer, intent(in) :: n
        integer :: four(4)
        integer, allocatable :: a(:), b(:), c(:), d(:), e(:), f(:), g(:)
        type(maker_t) :: maker
        four = 1
        allocate(a, mold=list(n))
        if (lbound(a, 1) /= 1 .or. ubound(a, 1) /= 3) error stop 21
        allocate(b, mold=2*list(n) + 1)
        if (lbound(b, 1) /= 1 .or. ubound(b, 1) /= 3) error stop 22
        allocate(c, mold=twice(n)*four)
        if (lbound(c, 1) /= 1 .or. ubound(c, 1) /= 4) error stop 23
        allocate(d, mold=square(four))
        if (lbound(d, 1) /= 1 .or. ubound(d, 1) /= 4) error stop 24
        allocate(e, mold=maker%make(n))
        if (lbound(e, 1) /= 1 .or. ubound(e, 1) /= 3) error stop 25
        allocate(f, mold=.next. four)
        if (lbound(f, 1) /= 1 .or. ubound(f, 1) /= 4) error stop 26
        allocate(g, mold=abs(four(1:twice(1))))
        if (lbound(g, 1) /= 1 .or. ubound(g, 1) /= 2) error stop 27
    end subroutine
end module

program allocate_mold_expression_01
    ! allocate(mold=) with an array expression takes its shape and type;
    ! the lower bounds are 1
    use allocate_mold_expression_01_mod
    implicit none
    integer, parameter :: dp = kind(1.d0)
    type :: holder_t
        real(dp), pointer :: src(:, :) => null()
        real, allocatable :: single(:, :)
    end type
    type(holder_t) :: h
    real(dp), target :: grid(2:4, 0:1)
    real(dp), allocatable :: d(:), e(:)
    real(dp) :: line(5)
    integer, allocatable :: i1(:)
    real, pointer :: p(:)
    complex(dp), allocatable :: z(:)
    logical, allocatable :: l(:)
    class(*), allocatable :: any_kind(:)
    integer :: n

    grid = 1.25_dp
    line = 2.5_dp
    n = 3
    allocate(d(-1:2))
    d = 3.5_dp

    ! Conversion functions
    h%src => grid
    allocate(h%single, mold=real(h%src, kind(1.0)))
    if (any(lbound(h%single) /= 1)) error stop 1
    if (any(shape(h%single) /= [3, 2])) error stop 2
    h%single = real(grid, kind(1.0))
    if (sum(h%single) /= 7.5) error stop 3
    allocate(i1, mold=int(line(2:n)))
    if (lbound(i1, 1) /= 1 .or. ubound(i1, 1) /= 2) error stop 4
    allocate(p, mold=real(d))
    if (lbound(p, 1) /= 1 .or. ubound(p, 1) /= 4) error stop 5
    allocate(z, mold=cmplx(d, kind=dp))
    if (lbound(z, 1) /= 1 .or. ubound(z, 1) /= 4) error stop 6

    ! Other elemental functions, STAT=
    allocate(e, stat=n, mold=merge(line, 0._dp, line > 1))
    if (n /= 0) error stop 7
    if (size(e) /= 5) error stop 8
    allocate(l, mold=(d > 0))
    if (lbound(l, 1) /= 1 .or. ubound(l, 1) /= 4) error stop 9

    ! The dynamic type
    allocate(any_kind, mold=real(d))
    if (size(any_kind) /= 4) error stop 10
    select type (any_kind)
    type is (real)
        any_kind = 1.5
        if (sum(any_kind) /= 6.0) error stop 11
    class default
        error stop 12
    end select

    ! The mold is only read
    if (any(d /= 3.5_dp)) error stop 13
    deallocate(p)
    call mold_with_function(3)
    print *, "ok"
end program
