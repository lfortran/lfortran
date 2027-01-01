! Regression test for:
! 1) Submodule global initializer naming: submodule names contain '@' in ASR
!    and must be mangled before forming initializer/guard symbol names.
! 2) Derived-type global with a default pointer component targeting another
!    module derived-type global: `z` must be set up only once (no duplicate
!    `.members_set_up` flag or leaked member allocation under --detect-leaks).
module global_init_14_a
    implicit none
    type :: t
        integer :: k = 7
        character(len=4) :: s = "abcd"
    end type
    type(t), target :: z
    type :: holder
        integer, pointer :: p => z%k
    end type
    type(holder) :: a

    interface
        module subroutine check_sub(val)
            integer, intent(out) :: val
        end subroutine
    end interface
end module global_init_14_a

submodule (global_init_14_a) global_init_14_sub
    implicit none
    integer, parameter :: n = 400000
    integer :: sub_arr(n) = 5
contains
    module subroutine check_sub(val)
        integer, intent(out) :: val
        val = sub_arr(1) + sub_arr(n)
        sub_arr(1) = 9
    end subroutine
end submodule global_init_14_sub

program global_init_14
    use global_init_14_a
    implicit none
    integer :: v
    if (z%k /= 7 .or. z%s /= "abcd") error stop 1
    if (.not. associated(a%p, z%k)) error stop 2
    if (a%p /= 7) error stop 3
    z%k = 42
    if (a%p /= 42) error stop 4
    call check_sub(v)
    if (v /= 10) error stop 5
    call check_sub(v)
    if (v /= 14) error stop 6
end program global_init_14
