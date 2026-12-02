module modules_97_m1
    implicit none
contains
    integer function bits(s)
        character(len=*), intent(in) :: s
        bits = storage_size(s)
    end function

    integer function inner_bits(s)
        character(len=*), intent(in) :: s
        inner_bits = twice()
    contains
        integer function twice()
            character(len=2*len(s)) :: t
            twice = storage_size(t)
        end function
    end function
end module
