! C caller passes CFI_establish (rank-1, rank-2) and strided CFI_section
! descriptors to bind(c) assumed-rank dummies (typed and type(*)) (#17321).
module bindc_assumed_rank_03_m
    use, intrinsic :: iso_c_binding, only: c_int
    implicit none
contains
    subroutine callee_int(x, erank, esize, eshape, evals) &
            bind(c, name="bindc_assumed_rank_03_callee_int")
        integer(c_int), intent(in) :: x(..)
        integer(c_int), value :: erank, esize
        integer(c_int), intent(in) :: eshape(erank)
        integer(c_int), intent(in) :: evals(esize)
        integer :: i

        if (rank(x) /= erank) error stop 1
        if (size(x) /= esize) error stop 2
        if (any(shape(x) /= eshape)) error stop 3
        do i = 1, erank
            if (size(x, i) /= eshape(i)) error stop 4
        end do

        select rank (x)
        rank (1)
            if (erank /= 1) error stop 5
            if (any(x /= evals)) error stop 6
        rank (2)
            if (erank /= 2) error stop 7
            if (any(x /= reshape(evals, [eshape(1), eshape(2)]))) error stop 8
        rank default
            error stop 9
        end select
    end subroutine

    subroutine callee_ts(x, erank, esize, eshape) &
            bind(c, name="bindc_assumed_rank_03_callee_ts")
        type(*), intent(in) :: x(..)
        integer(c_int), value :: erank, esize
        integer(c_int), intent(in) :: eshape(erank)
        integer :: i

        if (rank(x) /= erank) error stop 11
        if (size(x) /= esize) error stop 12
        if (any(shape(x) /= eshape)) error stop 13
        do i = 1, erank
            if (size(x, i) /= eshape(i)) error stop 14
        end do
    end subroutine
end module

program bindc_assumed_rank_03
    use bindc_assumed_rank_03_m
    implicit none
    interface
        subroutine drive() bind(c, name="bindc_assumed_rank_03_drive")
        end subroutine
    end interface
    call drive()
    print *, "ok"
end program
