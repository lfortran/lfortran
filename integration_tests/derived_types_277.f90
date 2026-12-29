module derived_types_277_m
    implicit none

    type :: u
        integer :: a = 1
    end type u

    real, target :: table(4) = [1.0, 2.0, 3.0, 4.0]
    real, target :: shifted(-1:2) = [10.0, 20.0, 30.0, 40.0]
    real, target :: mat(2, 3) = reshape([1.0, 2.0, 3.0, 4.0, 5.0, 6.0], [2, 3])
    type(u), target :: gu(3) = [u(11), u(22), u(33)]
    real, target :: other(2) = [100.0, 200.0]

    type :: t
        real, pointer :: row(:) => table
        real, pointer :: srow(:) => shifted
        real, pointer :: sec(:) => table(2:4)
        real, pointer :: stride_sec(:) => table(1:4:2)
        real, pointer :: p2d(:,:) => mat
        type(u), pointer :: up(:) => gu
        type(u), pointer :: usec(:) => gu(1:2)
    end type t

    type :: outer
        type(t) :: in
        integer :: k = 7
    end type outer

    type(t) :: ms
    type(t) :: marr(2)
    type(outer) :: mo

contains

    subroutine check(x)
        type(t), intent(in) :: x
        if (.not. associated(x%row, table)) error stop 1
        if (size(x%row) /= 4) error stop 2
        if (lbound(x%row, 1) /= 1 .or. ubound(x%row, 1) /= 4) error stop 3
        if (x%row(3) /= 3.0) error stop 4

        if (.not. associated(x%srow, shifted)) error stop 5
        if (size(x%srow) /= 4) error stop 6
        if (lbound(x%srow, 1) /= -1 .or. ubound(x%srow, 1) /= 2) error stop 7
        if (x%srow(-1) /= 10.0 .or. x%srow(2) /= 40.0) error stop 8

        if (size(x%sec) /= 3) error stop 9
        if (lbound(x%sec, 1) /= 1 .or. ubound(x%sec, 1) /= 3) error stop 10
        if (x%sec(1) /= 2.0 .or. x%sec(2) /= 3.0 .or. x%sec(3) /= 4.0) error stop 11

        if (size(x%stride_sec) /= 2) error stop 12
        if (x%stride_sec(1) /= 1.0 .or. x%stride_sec(2) /= 3.0) error stop 13

        if (.not. associated(x%p2d, mat)) error stop 14
        if (size(x%p2d, 1) /= 2 .or. size(x%p2d, 2) /= 3) error stop 15
        if (x%p2d(2, 3) /= 6.0) error stop 16

        if (.not. associated(x%up, gu)) error stop 17
        if (size(x%up) /= 3) error stop 18
        if (x%up(2)%a /= 22) error stop 19

        if (size(x%usec) /= 2) error stop 20
        if (x%usec(1)%a /= 11 .or. x%usec(2)%a /= 22) error stop 21
    end subroutine check

    subroutine reset_scalar(x)
        type(t), intent(out) :: x
    end subroutine reset_scalar

    subroutine reset_array(xs)
        type(t), intent(out) :: xs(:)
    end subroutine reset_array

end module derived_types_277_m

program derived_types_277
    use derived_types_277_m
    implicit none
    type(t) :: x
    type(t) :: xs(2)
    type(outer) :: o
    type(t), allocatable :: ax
    type(t), allocatable :: axs(:)
    integer :: i

    call check(x)

    x%row(3) = 99.0
    if (table(3) /= 99.0) error stop 22
    if (x%sec(2) /= 99.0) error stop 23
    if (x%stride_sec(2) /= 99.0) error stop 24
    x%sec(2) = 3.0
    if (table(3) /= 3.0) error stop 25

    do i = 1, 2
        call check(xs(i))
    end do

    call check(ms)
    do i = 1, 2
        call check(marr(i))
    end do
    if (mo%k /= 7) error stop 26
    call check(mo%in)
    if (o%k /= 7) error stop 27
    call check(o%in)

    allocate(ax)
    call check(ax)
    allocate(axs(2))
    do i = 1, 2
        call check(axs(i))
    end do

    x%row => other
    x%sec => null()
    call reset_scalar(x)
    call check(x)

    xs(1)%row => other
    xs(2)%sec => null()
    call reset_array(xs)
    do i = 1, 2
        call check(xs(i))
    end do

    print *, size(x%row), x%row(3)
end program derived_types_277
