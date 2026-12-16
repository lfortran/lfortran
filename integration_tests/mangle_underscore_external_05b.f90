subroutine mue05_sub(k, opt)
    implicit none
    integer, intent(inout) :: k
    logical, optional, intent(in) :: opt
    if (present(opt)) then
        if (opt) k = k + 10
    else
        k = k + 1
    end if
end subroutine

subroutine mue05_sub_r(x)
    implicit none
    real, intent(inout) :: x
    x = x + 2.5
end subroutine

integer function mue05_fn(k)
    implicit none
    integer, intent(in) :: k
    mue05_fn = k * 3
end function
