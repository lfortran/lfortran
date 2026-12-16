module modules_101_m2
    use modules_101_m1, only: trimmed
    implicit none
contains
    integer function viadecl(s)
        character(len=*), intent(in) :: s
        character(len=len(trimmed(s))) :: buf
        integer :: k(len(trimmed(s)))
        buf = s
        k = 1
        viadecl = len(buf) + 10*(size(k) - len(buf))
    end function

    integer function viadummy(s, n, a)
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(in) :: a(n)
        character(len=len(trimmed(s))) :: buf
        buf = s
        viadummy = sum(a) + len(buf)
    end function
end module
