! A SAVE statement without a list applies only to the program unit in which it
! appears, not to the unit after a BLOCK DATA or a submodule, nor to an
! interface body in its place.
block data save_54_block_data
    implicit none
    integer :: i
    common /save_54_c/ i
    save
    data i /3/
end block data

recursive subroutine save_54_after_block_data(n, v)
    implicit none
    integer, intent(in) :: n
    integer, intent(inout) :: v(0:2)
    integer :: k
    k = n
    if (n > 0) call save_54_after_block_data(n - 1, v)
    v(n) = k
end subroutine

module save_54_mod
    implicit none
    interface
        module subroutine in_submodule(n)
            integer, intent(out) :: n
        end subroutine
    end interface
contains
    subroutine before_interface_body(n)
        integer, intent(out) :: n
        save
        integer :: j
        logical :: first
        interface
            integer function save_54_f(x)
                integer, intent(in) :: x
            end function
        end interface
        data first /.true./
        if (first) j = 0
        first = .false.
        j = save_54_f(j)
        n = j
    end subroutine

    subroutine overwrite_stack()
        integer :: a(100)
        a = 77
        if (sum(a) /= 7700) error stop
    end subroutine
end module

submodule (save_54_mod) save_54_sub
    implicit none
    integer :: calls = 0
    save
contains
    module subroutine in_submodule(n)
        integer, intent(out) :: n
        calls = calls + 1
        n = calls
    end subroutine
end submodule

recursive subroutine save_54_after_submodule(n, v)
    implicit none
    integer, intent(in) :: n
    integer, intent(inout) :: v(0:2)
    integer :: k
    k = n
    if (n > 0) call save_54_after_submodule(n - 1, v)
    v(n) = k
end subroutine

integer function save_54_f(x)
    implicit none
    integer, intent(in) :: x
    save_54_f = x + 1
end function

program save_54
    use save_54_mod, only: before_interface_body, in_submodule, overwrite_stack
    implicit none
    interface
        recursive subroutine save_54_after_block_data(n, v)
            integer, intent(in) :: n
            integer, intent(inout) :: v(0:2)
        end subroutine
        recursive subroutine save_54_after_submodule(n, v)
            integer, intent(in) :: n
            integer, intent(inout) :: v(0:2)
        end subroutine
    end interface
    external :: save_54_block_data
    integer :: i, n, v(0:2)
    common /save_54_c/ i

    if (i /= 3) error stop

    v = -1
    call save_54_after_block_data(2, v)
    if (any(v /= [0, 1, 2])) error stop

    v = -1
    call save_54_after_submodule(2, v)
    if (any(v /= [0, 1, 2])) error stop

    do i = 1, 3
        call before_interface_body(n)
        if (n /= i) error stop
        call overwrite_stack()
        call in_submodule(n)
        if (n /= i) error stop
    end do
end program
