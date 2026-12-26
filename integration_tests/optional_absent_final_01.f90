module optional_absent_final_01_m
    ! An absent optional argument is not an object, so nothing is finalized
    ! for it in the calling procedure
    implicit none
    type :: oaf_basis
        real, allocatable :: v(:)
        integer, pointer :: counter => null()
    contains
        final :: basis_final
    end type
    type, abstract :: oaf_coord
    end type
    type, extends(oaf_coord) :: oaf_affine
        type(oaf_basis) :: basis
    end type
    type, extends(oaf_coord) :: oaf_curved
        real :: a = 0
    end type
    integer :: nfinal = 0
contains
    subroutine basis_final(this)
        type(oaf_basis), intent(inout) :: this
        nfinal = nfinal + 1
        if (associated(this%counter)) this%counter = this%counter - 1
        if (allocated(this%v)) deallocate(this%v)
    end subroutine

    subroutine add_class(x, b)
        integer, intent(inout) :: x
        class(oaf_basis), optional, intent(in) :: b
        x = x + 1
        if (present(b)) x = x + 10*size(b%v)
    end subroutine

    subroutine add_type(x, b)
        integer, intent(inout) :: x
        type(oaf_basis), optional, intent(in) :: b
        x = x + 1
        if (present(b)) x = x + 10*size(b%v)
    end subroutine

    subroutine add_arrays(x, b, c)
        integer, intent(inout) :: x
        type(oaf_basis), optional, intent(in) :: b(:)
        class(oaf_basis), optional, intent(in) :: c(:)
        x = x + 1
        if (present(b)) x = x + 10*size(b)
        if (present(c)) x = x + 100*size(c)
    end subroutine

    ! passes on a maybe absent argument
    subroutine forward(x, b)
        integer, intent(inout) :: x
        class(oaf_basis), optional, intent(in) :: b
        call add_class(x, b)
    end subroutine

    ! an unallocated actual argument is absent
    subroutine unallocated(x)
        integer, intent(inout) :: x
        type(oaf_basis), allocatable :: b
        class(oaf_basis), allocatable :: c
        call add_type(x, b)
        call add_class(x, c)
    end subroutine

    integer function vector(coord, basis) result(x)
        class(oaf_coord), intent(in) :: coord
        class(oaf_basis), optional, intent(in) :: basis
        x = 0
        select type (coord)
        class is (oaf_affine)
            call add_class(x, coord%basis)
        class default
            call add_class(x)
        end select
        call forward(x, basis)
    end function

    integer function calls() result(x)
        x = 0
        call add_class(x)
        call add_type(x)
        call add_arrays(x)
        call unallocated(x)
        block
            call add_class(x)
        end block
    end function
end module

program optional_absent_final_01
    use optional_absent_final_01_m
    implicit none
    type(oaf_affine) :: affine
    type(oaf_curved) :: curved
    integer :: x
    x = calls()
    if (x /= 6) error stop 1
    if (nfinal /= 0) error stop 2
    allocate(affine%basis%v(3))
    if (vector(curved) /= 2) error stop 3
    if (vector(affine) /= 32) error stop 4
    if (vector(curved, affine%basis) /= 32) error stop 5
    if (nfinal /= 0) error stop 6
    call add_class(x)
    call add_arrays(x)
    if (x /= 8) error stop 7
    if (nfinal /= 0) error stop 8
    if (size(affine%basis%v) /= 3) error stop 9
    print *, "ok"
end program
