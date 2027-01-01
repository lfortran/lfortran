module mmf01_mod
    use mmf01_dep, only: scale_it
    implicit none
    integer :: acc = 10
contains
    subroutine set_acc(v)
        integer, intent(in) :: v
        acc = v
    end subroutine set_acc

    integer function add_scaled(delta) result(r)
        integer, intent(in) :: delta
        r = acc + scale_it(delta)
    end function add_scaled
end module mmf01_mod

subroutine mmf01_ext_update(delta)
    use mmf01_mod, only: set_acc, add_scaled
    use mmf01_dep, only: dep_scale
    implicit none
    integer, intent(in) :: delta
    dep_scale = dep_scale + 1
    call set_acc(add_scaled(delta))
end subroutine mmf01_ext_update
