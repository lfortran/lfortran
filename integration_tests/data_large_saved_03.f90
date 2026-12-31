! Standalone external procedures (outside any module or program) initialize
! their large (> 1 MB) DATA arrays once at translation-unit startup, before
! main() runs, so branches past DATA, mutations before DATA, ENTRY, and
! concurrent OpenMP threads all observe the initial values.
subroutine ext_branch(k, r)
    implicit none
    integer, intent(in) :: k
    integer, intent(out) :: r
    integer, parameter :: n = 400000
    integer :: a(n), b(n)
    if (k == 1) go to 10
    data a /n*3/
    data b(4) /5/
    r = 0
    return
10  r = 10*a(9) + b(4)
    a(9) = a(9) + 1
end subroutine

subroutine ext_changed_before(k, r)
    implicit none
    integer, intent(in) :: k
    integer, intent(out) :: r
    integer, parameter :: n = 400000
    integer :: a(n)
    a(1) = a(1) + k
    data a /200000*3, 200000*4/
    r = a(1)
end subroutine

subroutine ext_first(k, r)
    implicit none
    integer, intent(in) :: k
    integer, intent(out) :: r
    integer, parameter :: n = 400000
    integer :: a(n)
    data a /200000*3, 200000*4/
    r = -k
    return
    entry ext_second(k, r)
    r = a(k)
    a(k) = a(k) + 10
end subroutine

integer function ext_table(i)
    implicit none
    integer, intent(in) :: i
    integer, parameter :: n = 400000
    integer :: a(2*n)
    data a /n*1, n*2/
    ext_table = a(i)
end function

subroutine ext_namelist(ok)
    implicit none
    logical, intent(out) :: ok
    integer, parameter :: n = 262200
    integer :: nml_arr(n)
    namelist /g/ nml_arr
    data nml_arr /n*7/
    character(len=256) :: line
    integer :: u, ios
    logical :: saw_name, saw_val

    ok = .false.
    if (nml_arr(1) /= 7 .or. nml_arr(n) /= 7) return
    open(newunit=u, status='scratch', form='formatted')
    write(u, nml=g)
    rewind(u)
    saw_name = .false.
    saw_val = .false.
    do
        read(u, '(A)', iostat=ios) line
        if (ios /= 0) exit
        if (index(line, '__lcompilers') > 0) then
            close(u)
            return
        end if
        if (index(line, 'nml_arr') > 0 .or. index(line, 'NML_ARR') > 0) then
            saw_name = .true.
        end if
        if (index(line, '7') > 0) then
            saw_val = .true.
        end if
        if (saw_name .and. saw_val) exit
    end do
    close(u)
    ok = saw_name .and. saw_val
end subroutine

subroutine ext_equiv(r1, r2, r3, r4)
    implicit none
    integer, intent(out) :: r1, r2, r3, r4
    integer, parameter :: n = 262200
    integer :: a(n), b(n)
    equivalence (a, b)
    data a(2:n) /262199*5/
    data b(1) /9/
    r1 = a(1)
    r2 = b(1)
    r3 = a(n)
    r4 = b(n)
end subroutine

program data_large_saved_03
    implicit none
    integer, parameter :: n = 400000
    integer :: r, i, bad, r1, r2, r3, r4
    logical :: ok
    interface
        subroutine ext_branch(k, r)
            integer, intent(in) :: k
            integer, intent(out) :: r
        end subroutine
        subroutine ext_changed_before(k, r)
            integer, intent(in) :: k
            integer, intent(out) :: r
        end subroutine
        subroutine ext_second(k, r)
            integer, intent(in) :: k
            integer, intent(out) :: r
        end subroutine
        integer function ext_table(i)
            integer, intent(in) :: i
        end function
        subroutine ext_namelist(ok)
            logical, intent(out) :: ok
        end subroutine
        subroutine ext_equiv(r1, r2, r3, r4)
            integer, intent(out) :: r1, r2, r3, r4
        end subroutine
    end interface

    call ext_branch(1, r)
    if (r /= 35) error stop 1
    call ext_branch(1, r)
    if (r /= 45) error stop 2

    call ext_changed_before(5, r)
    if (r /= 8) error stop 3
    call ext_changed_before(6, r)
    if (r /= 14) error stop 4

    call ext_second(n, r)
    if (r /= 4) error stop 5
    call ext_second(n, r)
    if (r /= 14) error stop 6

    bad = 0
    !$omp parallel do num_threads(4) schedule(static, 1) reduction(+: bad)
    do i = 1, 32
        if (ext_table(2*n + 1 - i) /= 2) bad = bad + 1
    end do
    !$omp end parallel do
    if (bad /= 0) error stop 7

    call ext_namelist(ok)
    if (.not. ok) error stop 8

    call ext_equiv(r1, r2, r3, r4)
    if (r1 /= 9 .or. r2 /= 9 .or. r3 /= 5 .or. r4 /= 5) error stop 9
end program
