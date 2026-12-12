module openmp_139_types
    implicit none
    type inner_t
        integer :: k = 1
    end type inner_t
    type outer_t
        type(inner_t), pointer :: d => null()
    end type outer_t
end module openmp_139_types

module openmp_139_use
    use openmp_139_types, only: outer_t, inner_t
    implicit none
contains
    subroutine work(o, total)
        type(outer_t), intent(inout) :: o
        integer, intent(out) :: total
        integer :: i
        total = 0
!$omp parallel do shared(o) private(i) reduction(+:total)
        do i = 1, 4
            if (associated(o%d)) then
                total = total + o%d%k
            end if
        end do
!$omp end parallel do
    end subroutine work
end module openmp_139_use

program openmp_139
    use openmp_139_types, only: outer_t, inner_t
    use openmp_139_use, only: work
    implicit none

    type local_outer_t
        type(inner_t), pointer :: d => null()
    end type local_outer_t

    type(inner_t), target :: inner
    type(outer_t) :: o
    type(local_outer_t) :: lo
    integer :: total, local_total, i

    ! Unassociated pointer component
    call work(o, total)
    if (total /= 0) error stop

    ! Associated pointer component
    inner%k = 7
    o%d => inner
    call work(o, total)
    if (total /= 28) error stop

    ! Program-scoped derived type with module-scoped pointer component
    lo%d => inner
    local_total = 0
!$omp parallel do shared(lo) private(i) reduction(+:local_total)
    do i = 1, 4
        if (associated(lo%d)) then
            local_total = local_total + lo%d%k
        end if
    end do
!$omp end parallel do
    if (local_total /= 28) error stop

    print *, total, local_total
end program openmp_139
