subroutine mmf03_ext(x, r)
    use mmf03_mod, only: sm2_val
    implicit none
    integer, intent(in) :: x
    integer, intent(out) :: r
    r = sm2_val(x)
end subroutine mmf03_ext
