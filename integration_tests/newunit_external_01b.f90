subroutine open_it_i4(ok)
    implicit none
    logical, intent(out) :: ok
    integer(4) :: lu
    character(len=5) :: s
    ok = .false.
    open(newunit=lu, status='scratch')
    if (lu >= 0) then
        close(lu)
        return
    end if
    write(lu, '(A)') 'hello'
    rewind(lu)
    read(lu, '(A)') s
    close(lu)
    ok = (s == 'hello')
end subroutine open_it_i4

subroutine open_it_i8(ok)
    use iso_fortran_env, only: int64
    implicit none
    logical, intent(out) :: ok
    integer(int64) :: lu
    character(len=5) :: s
    ok = .false.
    open(newunit=lu, status='scratch')
    if (lu >= 0_int64) then
        close(lu)
        return
    end if
    write(lu, '(A)') 'world'
    rewind(lu)
    read(lu, '(A)') s
    close(lu)
    ok = (s == 'world')
end subroutine open_it_i8
