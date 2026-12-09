module external_47_local
    use external_47_w
    implicit none
contains
    function local_s() result(r)
        character(len=4) :: r
        r = get_s()
    end function
end module

subroutine external_47_unrelated(x)
    integer, intent(out) :: x
    x = 5
end subroutine
