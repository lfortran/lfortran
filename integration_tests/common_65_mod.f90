module common_65_mod
    use, intrinsic :: iso_c_binding, only: c_int
    implicit none
    integer(c_int) :: x
    common /blk65/ x
contains
    subroutine set_x(v)
        integer(c_int), intent(in) :: v
        x = v
    end subroutine set_x
end module common_65_mod
