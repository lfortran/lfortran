subroutine separate_compilation_83_ext(x)
    use separate_compilation_83a, only: twice
    implicit none
    integer, intent(out) :: x
    x = twice(21)
end subroutine

integer function separate_compilation_83_add(a, b)
    implicit none
    integer, intent(in) :: a, b
    separate_compilation_83_add = a + b
end function
