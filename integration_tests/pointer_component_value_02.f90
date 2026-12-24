! A scalar pointer or allocatable component of a dummy argument in a
! specification expression.
module pointer_component_value_02_mod
    use iso_fortran_env, only: int64
    implicit none
    type :: sizes_t
        integer, pointer :: n => null()
        integer, pointer :: k => null()
        integer(int64), pointer :: n8 => null()
        integer, allocatable :: a
    end type
contains
    ! bounds of explicit-shape dummies and an automatic array
    subroutine bounds(s, x, y, z)
        type(sizes_t), intent(in) :: s
        real, intent(inout) :: x(s%n, s%k)
        integer, intent(in) :: y(s%n:)
        real, intent(in), optional :: z(s%n8, s%a)
        real :: w(s%n:s%k, s%a)
        if (any(shape(x) /= [2, 3])) error stop 1
        if (lbound(y, 1) /= 2 .or. ubound(y, 1) /= 4) error stop 2
        if (y(2) /= 7 .or. y(4) /= 9) error stop 3
        if (any(lbound(w) /= [2, 1]) .or. any(ubound(w) /= [3, 4])) error stop 4
        if (present(z)) then
            if (any(shape(z) /= [2, 4])) error stop 5
        end if
        x = x + 1
        call lengths(s, "abcdef")
    end subroutine

    subroutine lengths(s, text)
        type(sizes_t), intent(in) :: s
        character(len=s%n) :: c(s%k)
        character(len=*), intent(in) :: text
        c = text
        if (len(c) /= 2 .or. size(c) /= 3) error stop 6
        if (any(c /= text(1:2))) error stop 7
    end subroutine

    function squares(s) result(r)
        type(sizes_t), intent(in) :: s
        integer :: r(s%k)
        integer :: i
        r = [(i*i, i = 1, s%k)]
    end function
end module

program pointer_component_value_02
    use pointer_component_value_02_mod
    implicit none
    type(sizes_t) :: s
    real :: x(6), z(2, 4)
    allocate(s%n, s%k, s%n8, s%a)
    s%n = 2
    s%k = 3
    s%n8 = 2
    s%a = 4
    x = 0
    z = 0
    call bounds(s, x, [7, 8, 9])
    call bounds(s, x, [7, 8, 9], z)
    if (any(x /= 2)) error stop 8
    if (any(squares(s) /= [1, 4, 9])) error stop 9
    print *, "ok"
    deallocate(s%n, s%k, s%n8)
end program
