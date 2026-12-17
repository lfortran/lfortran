program namelist_51
    ! The end of a record after "name =" acts as a blank, so the values
    ! may begin on a later record
    implicit none
    type :: t
        integer :: y
    end type
    integer :: u, ierr
    integer :: n(2), m
    character(len=4) :: c(2)
    logical :: l
    type(t) :: d
    namelist /nl/ n, m, c, l, d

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

    ! A null value, then the next object name alone on a record and its
    ! equals sign on a later record
    call reset()
    open(newunit=u, status="scratch")
    write(u, '(A)') "&nl n ="
    write(u, '(A)') "m"
    write(u, '(A)') "= 3 /"
    rewind(u)
    read(u, nml=nl, iostat=ierr)
    close(u)
    if (ierr /= 0) error stop 15
    if (any(n /= [-1, -1])) error stop 16
    if (m /= 3) error stop 17

    ! The same with designators and blank records before the '='
    call reset()
    open(newunit=u, status="scratch")
    write(u, '(A)') "&nl m ="
    write(u, '(A)') "  n(2)"
    write(u, '(A)') ""
    write(u, '(A)') "  = 4, c ="
    write(u, '(A)') "d%y"
    write(u, '(A)') "= 5 /"
    rewind(u)
    read(u, nml=nl, iostat=ierr)
    close(u)
    if (ierr /= 0) error stop 18
    if (m /= -1) error stop 19
    if (any(n /= [-1, 4])) error stop 20
    if (any(c /= ['?   ', '?   '])) error stop 21
    if (d%y /= 5) error stop 22

    ! A value, then the next object name alone on a record
    call reset()
    open(newunit=u, status="scratch")
    write(u, '(A)') "&nl n = 1"
    write(u, '(A)') "m"
    write(u, '(A)') "= 3 /"
    rewind(u)
    read(u, nml=nl, iostat=ierr)
    close(u)
    if (ierr /= 0) error stop 23
    if (any(n /= [1, -1])) error stop 24
    if (m /= 3) error stop 25

    print *, "ok"

contains

    subroutine reset()
        n = -1
        m = -1
        c = '?'
        l = .false.
        d%y = -1
    end subroutine

end program
