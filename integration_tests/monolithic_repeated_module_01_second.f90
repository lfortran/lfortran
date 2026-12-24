module monolithic_repeated_module_01_second
    implicit none
contains
    integer function mrm01_close(n) result(r)
        use monolithic_repeated_module_01_mod, only: mrm01_n_open
        integer, intent(in) :: n
        mrm01_n_open = mrm01_n_open - n
        r = mrm01_n_open
    end function mrm01_close
end module monolithic_repeated_module_01_second
