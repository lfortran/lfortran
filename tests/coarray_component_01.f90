! An allocatable coarray component. Its handle is a hidden component of
! the type, appended after the others, and the component itself becomes a
! pointer to the coarray's local data. ALLOCATE and DEALLOCATE of the
! component allocate and free the coarray through that handle, and a
! coindexed reference through the object gets and puts through it, also
! inside a procedure the object is passed to.
module coarray_component_01_m
    implicit none
    type :: grid_t
        integer :: n = 0
        real, allocatable :: v(:,:)[:]
    end type
contains
    subroutine shift(g, img)
        type(grid_t), intent(inout) :: g
        integer, intent(in) :: img
        g%v(:, 1)[img] = g%v(:, 2)
    end subroutine
end module

program coarray_component_01
    use coarray_component_01_m
    implicit none
    type(grid_t) :: g
    real :: r(3)
    integer :: me, n
    me = this_image()
    n = num_images()
    g%n = 3
    allocate(g%v(g%n, 2)[*])
    g%v(:, 1) = 0
    g%v(:, 2) = me
    sync all
    if (me == 1) call shift(g, n)
    sync all
    r = g%v(:, 1)[n]
    if (any(r /= 1)) error stop 1
    if (g%v(2, 2)[n] /= n) error stop 2
    sync all
    deallocate(g%v)
    if (allocated(g%v)) error stop 3
    if (me == 1) print *, "ok"
end program
