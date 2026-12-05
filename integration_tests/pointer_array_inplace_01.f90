program pointer_array_inplace_01
    implicit none

    type :: spc_t
        real(8), pointer :: conc(:,:,:) => null()
    end type

    type :: chm_t
        type(spc_t), pointer :: s(:) => null()
    end type

    type :: met_t
        real(8), pointer :: ad(:,:,:) => null()
    end type

    type(spc_t), pointer :: spc(:)
    type(chm_t) :: chm
    type(met_t) :: met
    real(8), pointer :: p(:)
    real(8), pointer :: p4(:,:,:,:)
    real(8) :: a4(2, 2, 2, 2)
    integer :: i, j, k

    ! (a) Pointer array component of pointer struct array
    allocate(spc(2))
    allocate(spc(1)%conc(2, 3, 2))
    allocate(spc(2)%conc(2, 3, 2))
    do k = 1, 2
        do j = 1, 3
            do i = 1, 2
                spc(1)%conc(i, j, k) = real(i + 10*j + 100*k, 8)
                spc(2)%conc(i, j, k) = real(2*(i + 10*j + 100*k), 8)
            end do
        end do
    end do

    call scale_conc(spc, 1, 2.0d0)
    do k = 1, 2
        do j = 1, 3
            do i = 1, 2
                if (abs(spc(1)%conc(i, j, k) - real(i + 10*j + 100*k, 8) / 2.0d0) > 1.0d-12) then
                    error stop 1
                end if
            end do
        end do
    end do

    ! (b) INTENT(INOUT) vs INTENT(IN) dummy structs with pointer array components
    chm%s => spc
    allocate(met%ad(2, 3, 2))
    do k = 1, 2
        do j = 1, 3
            do i = 1, 2
                met%ad(i, j, k) = real(i + j + k, 8)
            end do
        end do
    end do

    call scale_conc_met(chm, met, 2, 4.0d0)
    do k = 1, 2
        do j = 1, 3
            do i = 1, 2
                if (abs(chm%s(2)%conc(i, j, k) - &
                        real(2*(i + 10*j + 100*k), 8) * real(i + j + k, 8) / 4.0d0) > 1.0d-12) then
                    error stop 2
                end if
            end do
        end do
    end do

    ! (c) Overlapping shifted pointer slice must still use a temporary
    allocate(p(6))
    p = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0]
    call shift_pointer_slice(p, 6)
    if (any(abs(p - [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0]) > 1.0d-12)) then
        error stop 3
    end if
    p = [10.0d0, 20.0d0, 30.0d0, 40.0d0, 50.0d0, 60.0d0]
    call shift_pointer_slice(p, 6)
    if (any(abs(p - [10.0d0, 11.0d0, 21.0d0, 31.0d0, 41.0d0, 51.0d0]) > 1.0d-12)) then
        error stop 4
    end if

    ! (d) 4D pointer slice assigned from unaliased array slices
    allocate(p4(2, 2, 2, 2))
    p4 = 0.0d0
    do k = 1, 2
        do j = 1, 2
            do i = 1, 2
                a4(i, j, k, 1) = real(i + 2*j + 4*k, 8)
                a4(i, j, k, 2) = real(10*i + 20*j + 40*k, 8)
            end do
        end do
    end do
    call blend_4d(p4, a4, 0.25d0, 0.75d0)
    do k = 1, 2
        do j = 1, 2
            do i = 1, 2
                if (abs(p4(i, j, k, 1) - (a4(i, j, k, 1) * 0.25d0 + a4(i, j, k, 2) * 0.75d0)) > 1.0d-12) then
                    error stop 5
                end if
            end do
        end do
    end do

    deallocate(p4)
    deallocate(p)
    deallocate(met%ad)
    deallocate(spc(1)%conc)
    deallocate(spc(2)%conc)
    deallocate(spc)

contains

    subroutine scale_conc(s, n, c)
        type(spc_t), pointer, intent(inout) :: s(:)
        integer, intent(in) :: n
        real(8), intent(in) :: c
        s(n)%conc = s(n)%conc / c
    end subroutine

    subroutine scale_conc_met(chm, met, n, c)
        type(chm_t), intent(inout) :: chm
        type(met_t), intent(in) :: met
        integer, intent(in) :: n
        real(8), intent(in) :: c
        chm%s(n)%conc = chm%s(n)%conc * met%ad / c
    end subroutine

    subroutine shift_pointer_slice(p, n)
        real(8), pointer, intent(inout) :: p(:)
        integer, intent(in) :: n
        p(2:n) = p(1:n-1) + 1.0d0
    end subroutine

    subroutine blend_4d(p, a, w1, w2)
        real(8), pointer, intent(inout) :: p(:,:,:,:)
        real(8), intent(in) :: a(:,:,:,:)
        real(8), intent(in) :: w1, w2
        p(:,:,:,1) = a(:,:,:,1) * w1 + a(:,:,:,2) * w2
    end subroutine

end program pointer_array_inplace_01
