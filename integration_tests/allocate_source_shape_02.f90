! An array function result with a run-time extent in SOURCE=, of a type with
! allocatable components and final subroutines: it is copied deeply, and its
! elements are finalized once, after the statement (F2018 7.5.6.3 p5).
module allocate_source_shape_02_mod
    implicit none
    type :: plain
        integer, allocatable :: v(:)
        character(len=:), allocatable :: s
    end type
    type :: t
        integer, allocatable :: v(:)
    contains
        final :: finalize_array, finalize_scalar
    end type
    integer :: finalized = 0, calls = 0
contains
    subroutine finalize_array(x)
        type(t), intent(inout) :: x(:)
        finalized = finalized + size(x)
    end subroutine

    subroutine finalize_scalar(x)
        type(t), intent(inout) :: x
        finalized = finalized + 1
    end subroutine

    function plain_result(n) result(r)
        integer, intent(in) :: n
        type(plain) :: r(n)
        integer :: i
        calls = calls + 1
        do i = 1, n
            allocate(r(i)%v(i))
            r(i)%v = i
            r(i)%s = repeat("q", i)
        end do
    end function

    function explicit_result(n) result(r)
        integer, intent(in) :: n
        type(t) :: r(n)
        integer :: i
        calls = calls + 1
        do i = 1, n
            allocate(r(i)%v(i))
            r(i)%v = i
        end do
    end function

    function allocatable_result(n) result(r)
        integer, intent(in) :: n
        type(t), allocatable :: r(:)
        integer :: i
        calls = calls + 1
        allocate(r(n))
        do i = 1, n
            allocate(r(i)%v(i))
            r(i)%v = i
        end do
    end function

    subroutine check_components()
        type(plain), allocatable :: a(:)
        integer :: n, i
        do n = 1, 4
            calls = 0
            allocate(a, source=plain_result(n))
            if (size(a) /= n .or. calls /= 1) error stop 1
            do i = 1, n
                if (size(a(i)%v) /= i) error stop 2
                if (any(a(i)%v /= i)) error stop 3
                if (a(i)%s /= repeat("q", i)) error stop 4
            end do
            a(1)%v = 100
            deallocate(a)
        end do
    end subroutine

    subroutine check_finalization()
        type(t), allocatable :: a(:), b(:), c(:)
        integer :: n
        n = 3
        calls = 0
        finalized = 0
        allocate(a, source=allocatable_result(n))
        if (size(a) /= 3 .or. calls /= 1) error stop 5
        if (finalized /= 3) error stop 6
        if (size(a(3)%v) /= 3 .or. sum(a(3)%v) /= 9) error stop 7
        finalized = 0
        allocate(b, c, source=explicit_result(n + 1))
        if (size(b) /= 4 .or. size(c) /= 4 .or. calls /= 2) error stop 8
        if (finalized /= 4) error stop 9
        if (sum(b(4)%v) /= 16 .or. sum(c(3)%v) /= 9) error stop 10
        finalized = 0
        deallocate(c)
        if (finalized /= 4) error stop 11
        if (sum(b(4)%v) /= 16) error stop 12
        finalized = 0
    end subroutine
end module

program allocate_source_shape_02
    use allocate_source_shape_02_mod
    implicit none
    call check_components()
    call check_finalization()
    ! the local variables a and b
    if (finalized /= 7) error stop 13
    print *, "ok"
end program
