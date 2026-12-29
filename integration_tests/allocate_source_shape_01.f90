! A function in MOLD= or SOURCE= of ALLOCATE is referenced once, also if its
! result is allocatable or a pointer, and the lower bounds of the objects are 1.
module allocate_source_shape_01_mod
    implicit none
    integer :: calls = 0
    real, target :: numbers(5) = [0, 1, 2, 3, 4]
contains
    function count_up(n) result(r)
        integer, intent(in) :: n
        real :: r(n)
        integer :: i
        calls = calls + 1
        do i = 1, n
            r(i) = i
        end do
    end function

    function allocatable_result(n) result(r)
        integer, intent(in) :: n
        real, allocatable :: r(:)
        calls = calls + 1
        allocate(r(n))
        r = 9
    end function

    function allocatable_from_zero(n) result(r)
        integer, intent(in) :: n
        real, allocatable :: r(:)
        integer :: i
        calls = calls + 1
        allocate(r(0:n))
        do i = 0, n
            r(i) = i
        end do
    end function

    function pointer_from_zero(n) result(r)
        integer, intent(in) :: n
        real, pointer :: r(:)
        calls = calls + 1
        r(0:) => numbers(1:n + 1)
    end function

    function next_extent() result(r)
        integer :: r
        calls = calls + 1
        r = calls
    end function

    subroutine check_allocatable_result_and_mold()
        real, allocatable :: a(:)
        integer :: n
        calls = 0
        n = 3
        allocate(a, source=allocatable_result(n))
        if (size(a) /= 3 .or. any(a /= 9) .or. calls /= 1) error stop 1
        deallocate(a)
        calls = 0
        allocate(a, mold=count_up(n))
        if (size(a) /= 3) error stop 2
        deallocate(a)
        ! The bounds of an allocatable result need its evaluation, once.
        calls = 0
        allocate(a, mold=allocatable_result(n + 1))
        if (size(a) /= 4 .or. calls /= 1) error stop 3
        deallocate(a)
        calls = 0
        allocate(a, source=count_up(next_extent()))
        if (size(a) /= 1 .or. calls /= 2) error stop 4
    end subroutine

    ! A function reference is not a whole array: its lower bound is 1, even if
    ! that of the result variable is 0.
    subroutine check_lower_bound_of_result()
        real, allocatable :: a(:), b(:), c(:), d(:)
        class(*), allocatable :: e(:)
        integer :: n
        n = 3
        calls = 0
        allocate(a, source=allocatable_from_zero(n))
        if (lbound(a, 1) /= 1 .or. ubound(a, 1) /= 4) error stop 5
        if (any(a /= [0, 1, 2, 3])) error stop 6
        allocate(b, mold=allocatable_from_zero(n))
        if (lbound(b, 1) /= 1 .or. ubound(b, 1) /= 4) error stop 7
        allocate(c, source=pointer_from_zero(n))
        if (lbound(c, 1) /= 1 .or. ubound(c, 1) /= 4) error stop 8
        if (any(c /= [0, 1, 2, 3])) error stop 9
        allocate(d, mold=pointer_from_zero(n))
        if (lbound(d, 1) /= 1 .or. ubound(d, 1) /= 4) error stop 10
        allocate(e, source=allocatable_from_zero(n))
        if (lbound(e, 1) /= 1 .or. ubound(e, 1) /= 4) error stop 11
        if (calls /= 5) error stop 12
    end subroutine
end module

program allocate_source_shape_01
    use allocate_source_shape_01_mod
    implicit none
    call check_allocatable_result_and_mold()
    call check_lower_bound_of_result()
    print *, "ok"
end program
