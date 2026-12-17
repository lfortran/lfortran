program namelist_51
    ! The end of a record after "name =" acts as a blank, so the values
    ! may begin on a later record
    implicit none
    integer :: u, ierr
    integer :: n(2), m
    character(len=4) :: c(2)
    logical :: l
    namelist /nl/ n, m, c, l

    ! Numeric values on the next record
    call reset()
    open(newunit=u, status="scratch")
    write(u, '(A)') "&nl"
    write(u, '(A)') "  n ="
    write(u, '(A)') "      1, 2"
    write(u, '(A)') "/"
    rewind(u)
    read(u, nml=nl, iostat=ierr)
    close(u)
    if (ierr /= 0) error stop 1
    if (any(n /= [1, 2])) error stop 2

    ! Blanks before the end of the record, then empty records
    call reset()
    open(newunit=u, status="scratch")
    write(u, '(A)') "&nl n =   "
    write(u, '(A)') ""
    write(u, '(A)') "   "
    write(u, '(A)') "   3, 4 /"
    rewind(u)
    read(u, nml=nl, iostat=ierr)
    close(u)
    if (ierr /= 0) error stop 3
    if (any(n /= [3, 4])) error stop 4

    ! Character values on the next record
    call reset()
    open(newunit=u, status="scratch")
    write(u, '(A)') "&nl c ="
    write(u, '(A)') "'ab', 'cd' /"
    rewind(u)
    read(u, nml=nl, iostat=ierr)
    close(u)
    if (ierr /= 0) error stop 5
    if (any(c /= ['ab  ', 'cd  '])) error stop 6

    ! Several objects, each with its values on the following record
    call reset()
    open(newunit=u, status="scratch")
    write(u, '(A)') "&nl"
    write(u, '(A)') "n ="
    write(u, '(A)') "5, 6"
    write(u, '(A)') "c ="
    write(u, '(A)') "'ef',"
    write(u, '(A)') "'gh'"
    write(u, '(A)') "l ="
    write(u, '(A)') "t m ="
    write(u, '(A)') "7"
    write(u, '(A)') "/"
    rewind(u)
    read(u, nml=nl, iostat=ierr)
    close(u)
    if (ierr /= 0) error stop 7
    if (any(n /= [5, 6])) error stop 8
    if (any(c /= ['ef  ', 'gh  '])) error stop 9
    if (.not. l) error stop 10
    if (m /= 7) error stop 11

    ! A null value followed by the next object on the next record
    call reset()
    open(newunit=u, status="scratch")
    write(u, '(A)') "&nl n ="
    write(u, '(A)') "m = 8 /"
    rewind(u)
    read(u, nml=nl, iostat=ierr)
    close(u)
    if (ierr /= 0) error stop 12
    if (any(n /= [-1, -1])) error stop 13
    if (m /= 8) error stop 14

    print *, "ok"

contains

    subroutine reset()
        n = -1
        m = -1
        c = '?'
        l = .false.
    end subroutine

end program
