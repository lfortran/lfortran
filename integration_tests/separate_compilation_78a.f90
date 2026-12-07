module separate_compilation_78_base
    implicit none
    character(len=5) :: str = "hello"
end module

module separate_compilation_78_mod
    use separate_compilation_78_base, only: str
    implicit none
contains
    subroutine check_sub(res)
        character(len=2), intent(out) :: res
        res = str(2:3)
    end subroutine
end module
