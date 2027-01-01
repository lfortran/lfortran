program source_suffix_01
    use source_suffix_01_a, only: f_a
    use source_suffix_01_b, only: f_b
    use source_suffix_01_c, only: f_c
    implicit none
    interface
        integer function f_d(i)
            integer, intent(in) :: i
        end function
    end interface
    if (f_a(1) /= 2) error stop 1
    if (f_b(1) /= 3) error stop 2
    if (f_c(1) /= 4) error stop 3
    if (f_d(1) /= 5) error stop 4
end program source_suffix_01
