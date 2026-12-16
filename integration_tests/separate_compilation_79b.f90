module separate_compilation_79b
    implicit none
contains
    integer function n_b(s)
        use separate_compilation_79a, only: trimmed
        character(len=*), intent(in) :: s
        n_b = len(trimmed(s))
    end function
end module
