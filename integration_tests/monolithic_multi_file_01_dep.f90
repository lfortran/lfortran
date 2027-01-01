module mmf01_dep
    implicit none
    integer :: dep_scale = 3
contains
    integer function scale_it(x) result(r)
        integer, intent(in) :: x
        r = x * dep_scale
    end function scale_it
end module mmf01_dep
