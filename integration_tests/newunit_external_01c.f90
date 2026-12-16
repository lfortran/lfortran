subroutine open_it_again(ok)
    implicit none
    logical, intent(out) :: ok
    integer :: lu
    character(len=4) :: s
    ok = .false.
    open(newunit=lu, status='scratch')
    if (lu >= 0) then
        close(lu)
        return
    end if
    write(lu, '(A)') 'test'
    rewind(lu)
    read(lu, '(A)') s
    close(lu)
    ok = (s == 'test')
end subroutine open_it_again
