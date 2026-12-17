module openmp_146_mod
    implicit none
contains
    subroutine scale_states(nstate, nnr, psis)
        integer, intent(in) :: nstate, nnr
        real(8), target, intent(inout) :: psis(nnr, nstate)
        real(8), pointer :: vpot(:)
        integer :: i, ir
        vpot => psis(:, 1)
        !$omp parallel
        !$omp do
        do i = 2, nstate
            !$omp parallel do private(ir)
            do ir = 1, nnr
                psis(ir, i) = vpot(ir)*psis(ir, i)
            end do
        end do
        !$omp end do
        !$omp end parallel
    end subroutine scale_states

    subroutine scale_states_shared(nstate, nnr, psis)
        integer, intent(in) :: nstate, nnr
        complex(8), target, intent(inout) :: psis(nnr, nstate)
        complex(8), pointer :: vpot(:)
        integer :: i, ir
        vpot => psis(:, 1)
        !$omp parallel shared(vpot)
        !$omp do
        do i = 2, nstate
            !$omp parallel do private(ir)
            do ir = 1, nnr
                psis(ir, i) = vpot(ir)*psis(ir, i)
            end do
        end do
        !$omp end do
        !$omp end parallel
    end subroutine scale_states_shared
end module openmp_146_mod

program openmp_146
    use openmp_146_mod, only: scale_states, scale_states_shared
    implicit none
    integer, parameter :: nstate = 4, nnr = 100
    real(8) :: psis(nnr, nstate)
    complex(8) :: zpsis(nnr, nstate)
    integer :: i

    psis(:, 1) = 2.0d0
    zpsis(:, 1) = (0.0d0, 1.0d0)
    do i = 2, nstate
        psis(:, i) = real(i, 8)
        zpsis(:, i) = cmplx(i, 0, 8)
    end do

    call scale_states(nstate, nnr, psis)
    call scale_states_shared(nstate, nnr, zpsis)

    print *, psis(1, 2:nstate)
    print *, zpsis(1, 2:nstate)
    if (any(psis(:, 1) /= 2.0d0)) error stop 1
    do i = 2, nstate
        if (any(psis(:, i) /= 2.0d0*i)) error stop 2
        if (any(zpsis(:, i) /= cmplx(0, i, 8))) error stop 3
    end do
end program openmp_146
