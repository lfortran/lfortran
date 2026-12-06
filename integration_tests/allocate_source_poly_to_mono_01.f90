program allocate_source_poly_to_mono_01
    implicit none
    type :: base_t
        integer :: x = 0
        integer, allocatable :: arr(:)
    end type
    type(base_t) :: src_val
    type(base_t), allocatable :: dst

    src_val%x = 99
    allocate(src_val%arr(2))
    src_val%arr = [3, 4]
    call clone_from_poly(src_val, dst)
    if (.not. allocated(dst)) error stop 1
    if (dst%x /= 99) error stop 2
    if (.not. allocated(dst%arr)) error stop 3
    if (any(dst%arr /= [3, 4])) error stop 4
    print *, "ok"
contains
    subroutine clone_from_poly(src, out)
        class(base_t), intent(in) :: src
        type(base_t), allocatable, intent(out) :: out
        allocate(out, source=src)
    end subroutine
end program
