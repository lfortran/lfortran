! A module with a runtime-initialized variable, used by a module defined
! alongside an unrelated global procedure (#17288).
module external_47_w
    implicit none
    type :: tc
        character(len=4) :: s
    end type
    type(tc) :: arr(2) = tc("abcd")
contains
    function get_s() result(r)
        character(len=4) :: r
        r = arr(2)%s
    end function

    integer function unused_w()
        unused_w = 123
    end function
end module
