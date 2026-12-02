module modules_96_m3
    use modules_96_m2, only: twice
    implicit none
contains
    integer function quadruple(n)
        integer, intent(in) :: n
        quadruple = twice(twice(n))
    end function
end module
