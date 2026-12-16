! transfer of deferred-length, assumed-length, and runtime-length character
! scalars, plus runtime-sized slice, array constructor, and function result
! sources to an array mold (#17587)
program transfer_50
    use iso_fortran_env, only: int32, real64
    implicit none
    character(:), allocatable :: str
    integer(int32) :: k(2), k1(1), k4(4), mold(1)
    integer(1) :: b5(5)
    real(real64) :: a(2)
    integer :: n

    ! Deferred-length character scalar
    str = "wxyzpqrs"
    if (size(transfer(str, [0])) /= 2) error stop 1
    if (size(transfer(str, [0_1])) /= 8) error stop 2
    k = transfer(str, k)
    if (k(1) /= 2054781047 .or. k(2) /= 1936879984) error stop 3

    ! Non-multiple length
    str = "abcde"
    if (size(transfer(str, [0])) /= 2) error stop 4
    if (size(transfer(str, [0_1])) /= 5) error stop 5
    b5 = transfer(str, b5)
    if (any(b5 /= [97_1, 98_1, 99_1, 100_1, 101_1])) error stop 6

    ! Reassigned to a different length
    str = "abcd"
    if (size(transfer(str, [0])) /= 1) error stop 7
    k1 = transfer(str, k1)
    if (k1(1) /= 1684234849) error stop 8

    ! Zero-length deferred character scalar
    str = ""
    if (size(transfer(str, [0])) /= 0) error stop 9
    if (size(transfer(str, [0_1])) /= 0) error stop 10

    ! Deferred-length local, assumed-length dummy, and runtime-length dummy
    call check_deferred_local()
    call check_assumed_len("wxyzpqrs")
    call check_runtime_len("wxyzpqrs", 8)

    ! Runtime-sized array slice and array constructor
    a = [1.0_real64, 2.0_real64]
    n = 2
    if (size(transfer(a(1:n), mold, 4)) /= 4) error stop 11
    if (size(transfer(a(1:n), mold)) /= 4) error stop 12
    k4 = transfer(a(1:n), mold)
    if (any(k4 /= [0, 1072693248, 0, 1073741824])) error stop 13

    if (size(transfer((/ a(1:n) /), mold, 4)) /= 4) error stop 14
    if (size(transfer((/ a(1:n) /), mold)) /= 4) error stop 15
    k4 = transfer((/ a(1:n) /), mold)
    if (any(k4 /= [0, 1072693248, 0, 1073741824])) error stop 16

    ! Runtime-sized function result
    n = 8
    if (size(transfer(fi(n), [0])) /= 2) error stop 17
    k = transfer(fi(n), k)
    if (k(1) /= 67305985 .or. k(2) /= 134678021) error stop 18

    print *, "OK"
contains
    subroutine check_deferred_local()
        character(:), allocatable :: s
        integer(int32) :: r(2)
        s = "wxyzpqrs"
        if (size(transfer(s, [0])) /= 2) error stop 19
        r = transfer(s, r)
        if (r(1) /= 2054781047 .or. r(2) /= 1936879984) error stop 20
    end subroutine

    subroutine check_assumed_len(s)
        character(*), intent(in) :: s
        integer(int32) :: r(2)
        if (size(transfer(s, [0])) /= 2) error stop 21
        r = transfer(s, r)
        if (r(1) /= 2054781047 .or. r(2) /= 1936879984) error stop 22
    end subroutine

    subroutine check_runtime_len(s, m)
        integer, intent(in) :: m
        character(m), intent(in) :: s
        integer(int32) :: r(2)
        if (size(transfer(s, [0])) /= 2) error stop 23
        r = transfer(s, r)
        if (r(1) /= 2054781047 .or. r(2) /= 1936879984) error stop 24
    end subroutine

    function fi(m) result(r)
        integer, intent(in) :: m
        integer(1) :: r(m)
        integer :: i
        do i = 1, m
            r(i) = int(i, 1)
        end do
    end function
end program transfer_50
