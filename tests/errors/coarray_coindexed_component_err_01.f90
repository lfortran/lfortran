! Semantic error diagnostics for coindexed derived-type component selections.
module coarray_coindexed_component_err_01_mod
    implicit none
    type :: inner
        integer :: x = 0
    end type
    type :: box
        integer :: x = 0
        type(inner), allocatable :: b[:]
    contains
        procedure :: get_x
        procedure :: set_x
    end type
contains
    integer function get_x(this)
        class(box), intent(in) :: this
        get_x = this%x
    end function

    subroutine set_x(this, v)
        class(box), intent(inout) :: this
        integer, intent(in) :: v
        this%x = v
    end subroutine
end module

program coarray_coindexed_component_err_01
    use coarray_coindexed_component_err_01_mod
    implicit none
    type(box) :: b[*]
    type(box) :: arr(2)[*]
    type(box) :: plain
    type(inner) :: ti
    integer :: v, s(2)

    ! Multiple image selectors on a designator
    ti = b[1]%b[1]
    v = b[1]%b[1]%x

    ! Type-bound procedure invocation on a coindexed object (F2018 C1529)
    v = b[1]%get_x()
    call b[1]%set_x(1)

    ! Non-coarray with coindex before component selection
    v = plain[1]%x

    ! Wrong corank
    v = b[1, 2]%x

    ! Missing array subscripts on coarray array before component selection
    s = arr[1]%x
end program
