! Module co-located in the same translation unit as `program global_init_13`
! and used by a separately compiled module (`global_init_13_m2`) with its own
! startup initializer. `global_init_13_m2`'s static constructor invokes
! `global_init_13_m1`'s initializer before `main()`, so `main()` must call the
! run-once guarded struct-member setup helper rather than re-running setup
! unguarded and overwriting `items` with component defaults.
module global_init_13_m1
    implicit none

    type :: tagged_t
        integer :: id = -1
        character(len=4) :: tag = "def!"
    end type

    type(tagged_t) :: items(2) = tagged_t(11, "init")
    integer :: vals(300) = 7
end module global_init_13_m1

program global_init_13
    use global_init_13_m1
    implicit none
    interface
        subroutine global_init_13_check_m2(step)
            integer, intent(in) :: step
        end subroutine global_init_13_check_m2
    end interface

    call global_init_13_check_m2(1)
    if (items(1)%id /= 11 .or. items(2)%id /= 11) error stop 1
    if (items(1)%tag /= "init" .or. items(2)%tag /= "init") error stop 2
    if (any(vals /= 7)) error stop 3

    items(1)%id = 42
    items(1)%tag = "mut!"
    vals(1) = 99

    call global_init_13_check_m2(2)
    print *, "ok"
end program global_init_13
