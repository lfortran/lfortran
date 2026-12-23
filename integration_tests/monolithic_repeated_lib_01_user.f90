module monolithic_repeated_lib_01_user
    use monolithic_repeated_lib_01_mod, only: mrl01_twice
    implicit none
contains
    integer function mrl01_four_times(i) result(r)
        integer, intent(in) :: i
        r = mrl01_twice(mrl01_twice(i))
    end function mrl01_four_times
end module monolithic_repeated_lib_01_user
