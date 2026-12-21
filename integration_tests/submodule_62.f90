module submodule_62_m
    implicit none
    type :: box_t
        integer :: val = 0
    end type
    integer, protected :: x = 0
    integer, protected :: arr(3) = 0
    type(box_t), protected :: b
    interface
        module subroutine set_x(v)
            integer, intent(in) :: v
        end subroutine
        module subroutine set_arr(v)
            integer, intent(in) :: v
        end subroutine
    end interface
end module

submodule (submodule_62_m) submodule_62_sm
contains
    module subroutine set_x(v)
        integer, intent(in) :: v
        x = v
        b%val = v + 1
        call bump_x()
    contains
        subroutine bump_x()
            x = x + 10
        end subroutine
    end subroutine
end submodule

submodule (submodule_62_m:submodule_62_sm) submodule_62_sm2
contains
    module subroutine set_arr(v)
        integer, intent(in) :: v
        arr(1:3) = v
        arr(2) = v + 5
    end subroutine
end submodule

program submodule_62
    use submodule_62_m
    implicit none
    call set_x(42)
    call set_arr(7)
    if (x /= 52) error stop 1
    if (b%val /= 43) error stop 2
    if (arr(1) /= 7 .or. arr(2) /= 12 .or. arr(3) /= 7) error stop 3
end program
