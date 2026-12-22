subroutine mmf01_ext_read(out_val)
    use mmf01_mod, only: acc
    implicit none
    integer, intent(out) :: out_val
    out_val = acc
end subroutine mmf01_ext_read
