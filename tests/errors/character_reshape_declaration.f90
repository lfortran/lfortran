subroutine s(c)
    ! Not supported yet: the bound needs the values of `reshape`
    implicit none
    character(*), intent(in) :: c(:)
    integer :: y(size(transfer(reshape(c, [4]), [1])))
    print *, size(y)
end subroutine
