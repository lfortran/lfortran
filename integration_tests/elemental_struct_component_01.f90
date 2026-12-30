! An elemental function of a component of an explicit-shape array of
! derived type: the shapes of the operands are checked outside of the call
module elemental_struct_component_01_mod
    implicit none
    integer, parameter :: dp = kind(1.d0)

    type :: probe_t
        real(dp) :: depth
        real(dp) :: heat
        real(dp) :: raw(2)
    end type
contains
    elemental function shifted(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = x + 0.5_dp
    end function

    elemental function scaled(x, factor) result(y)
        real(dp), intent(in) :: x
        integer, intent(in) :: factor
        real(dp) :: y
        y = x*factor
    end function

    subroutine check(n, dummy, last)
        integer, intent(in) :: n
        type(probe_t), intent(inout) :: dummy(n), last(*)
        type(probe_t) :: local(n), plane(2, n), low(0:n)
        type(probe_t), allocatable :: owned(:)
        real(dp) :: r(n), s(2, n)
        real(dp), allocatable :: grown(:)
        logical :: warm(n)
        integer :: i

        allocate(owned(n), grown(n))
        low(0)%depth = -1
        do i = 1, n
            local(i)%depth = i
            local(i)%heat = 10*i
            local(i)%raw = [i, -i]
            dummy(i) = local(i)
            last(i) = local(i)
            owned(i) = local(i)
            low(i) = local(i)
            plane(1, i) = local(i)
            plane(2, i) = local(i)
        end do

        r = shifted(local%depth)
        if (any(r /= [(i + 0.5_dp, i = 1, n)])) error stop 1
        r = shifted(dummy%heat)
        if (any(r /= [(10*i + 0.5_dp, i = 1, n)])) error stop 2
        r = shifted(local%raw(2))
        if (any(r /= [(-i + 0.5_dp, i = 1, n)])) error stop 3
        r = shifted(local(1:n)%depth) + shifted(last(1:n)%depth)
        if (any(r /= [(2*i + 1, i = 1, n)])) error stop 4
        r = shifted(owned%depth)*2 - local%depth
        if (any(r /= [(i + 1, i = 1, n)])) error stop 5
        r = shifted(shifted(local%depth))
        if (any(r /= [(i + 1, i = 1, n)])) error stop 6
        r = scaled(local%depth, 3)
        if (any(r /= [(3*i, i = 1, n)])) error stop 7
        s = shifted(plane%heat)
        if (any(s(1, :) /= [(10*i + 0.5_dp, i = 1, n)])) error stop 8
        if (any(s(2, :) /= s(1, :))) error stop 9
        r = shifted(low(1:)%depth)
        if (any(r /= [(i + 0.5_dp, i = 1, n)])) error stop 10

        ! The component of such an array as the variable
        local%heat = shifted(local%depth)*4
        if (any(local%heat /= [(4*i + 2, i = 1, n)])) error stop 11
        owned%heat = max(shifted(dummy%depth), 2._dp)
        if (any(owned%heat /= [(max(i + 0.5_dp, 2._dp), i = 1, n)])) error stop 12

        grown = shifted(local%depth)
        if (size(grown) /= n) error stop 13
        if (any(grown /= [(i + 0.5_dp, i = 1, n)])) error stop 14

        if (sum(shifted(local%depth)) /= sum(grown)) error stop 15
        if (maxval(shifted(local%depth) + grown) /= 2*n + 1) error stop 16
        warm = shifted(local%depth) > 2
        if (count(warm) /= n - 1) error stop 17
        if (.not. all(shifted(local%depth) < n + 1)) error stop 18
        where (shifted(local%depth) > 2)
            r = shifted(local%raw(1))
        elsewhere
            r = 0
        end where
        if (r(1) /= 0) error stop 19
        if (any(r(2:) /= [(i + 0.5_dp, i = 2, n)])) error stop 20
    end subroutine
end module

program elemental_struct_component_01
    use elemental_struct_component_01_mod
    implicit none
    type(probe_t) :: a(4), b(5)
    call check(4, a, b)
    print *, "ok"
end program
