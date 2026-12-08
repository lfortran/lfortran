module nested_vars_38_mod
    implicit none
contains
    subroutine sub()
        character(len=10) :: prefix_
        integer :: n

        prefix_ = "abc"
        n = 4
        if (pre() /= "abc") error stop 1
        if (len(pre()) /= 3) error stop 2
        if (sized() /= "wxyz") error stop 3
        if (len(sized()) /= 4) error stop 4

        call sibling()

        block
            character(len=10) :: prefix_
            prefix_ = "123456"
            if (pre() /= "abc") error stop 5
            if (len(pre()) /= 3) error stop 6
        end block

        prefix_ = "hello"
        if (pre() /= "hello") error stop 7
        if (len(pre()) /= 5) error stop 8
    contains
        function pre() result(ostr)
            character(len=len_trim(prefix_)) :: ostr
            ostr = trim(prefix_)
        end function pre

        function sized() result(ostr)
            character(len=n) :: ostr
            ostr = "wxyz"
        end function sized

        subroutine sibling()
            if (pre() /= "abc") error stop 9
            if (len(pre()) /= 3) error stop 10
            if (sized() /= "wxyz") error stop 11
        end subroutine sibling
    end subroutine sub
end module nested_vars_38_mod

program nested_vars_38
    use nested_vars_38_mod, only: sub
    implicit none
    call sub()
    print *, "ok"
end program nested_vars_38
