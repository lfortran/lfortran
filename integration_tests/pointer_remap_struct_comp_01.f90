program pointer_remap_struct_comp_01
    implicit none
    type :: axis_t
        real(8), pointer :: data(:,:) => null()
    end type
    type(axis_t) :: axes(2)
    real(8), target :: work(6)
    integer :: i

    work = [(real(i, 8), i = 1, 6)]
    axes(1)%data(0:1, 0:2) => work
    if (any(lbound(axes(1)%data) /= [0, 0])) error stop 1
    if (any(ubound(axes(1)%data) /= [1, 2])) error stop 2
    if (abs(axes(1)%data(0, 0) - 1.0d0) > 1.0d-14) error stop 3
    if (abs(axes(1)%data(1, 0) - 2.0d0) > 1.0d-14) error stop 4
    if (abs(axes(1)%data(0, 2) - 5.0d0) > 1.0d-14) error stop 5
    if (abs(axes(1)%data(1, 2) - 6.0d0) > 1.0d-14) error stop 6
    print *, "ok"
end program
