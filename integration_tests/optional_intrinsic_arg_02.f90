! Allocatable and pointer optional dummy arguments, and optional dummy
! arguments that are shared in an OpenMP region, as optional arguments of an
! intrinsic function: absent and present, written directly and as operands.
module optional_intrinsic_arg_02_mod
implicit none
contains
subroutine check_allocatable(back, size, y, expected)
    logical, intent(in), optional, allocatable :: back
    integer(8), intent(in), optional, allocatable :: size
    real, intent(in), optional, allocatable :: y
    integer, intent(in) :: expected(3)
    character(40) :: line
    integer :: i, j
    complex :: z
    write(line, *) index("abcabc", "b", back), scan("abcabc", "b", back)
    read(line, *) i, j
    if (i /= expected(1) .or. j /= expected(1)) error stop
    if (index("abcabc", "b", back) + scan("abcabc", "b", back) /= 2*expected(1)) error stop
    write(line, *) verify("abcabc", "b", back)
    read(line, *) i
    if (i /= merge(1, 6, expected(1) == 2)) error stop
    write(line, *) ishftc(255, 4, size)
    read(line, *) i
    if (i /= expected(2)) error stop
    if (ishftc(255, 4, size) - 1 /= expected(2) - 1) error stop
    write(line, *) cmplx(1.0, y)
    read(line, *) z
    if (z /= cmplx(1.0, real(expected(3)))) error stop
    if (cmplx(1.0, y) + 1.0 /= cmplx(2.0, real(expected(3)))) error stop
    ! GFortran crashes here if the allocatable argument is absent
    if (present(size)) then
        write(line, *) selected_real_kind(6, size)
        read(line, *) i
        if (i /= kind(1.0)) error stop
    end if
end subroutine
subroutine check_pointer(back, size, y, expected)
    logical, intent(in), optional, pointer :: back
    integer(8), intent(in), optional, pointer :: size
    real, intent(in), optional, pointer :: y
    integer, intent(in) :: expected(3)
    character(40) :: line
    integer :: i, j
    complex :: z
    write(line, *) index("abcabc", "b", back), scan("abcabc", "b", back)
    read(line, *) i, j
    if (i /= expected(1) .or. j /= expected(1)) error stop
    if (index("abcabc", "b", back) + scan("abcabc", "b", back) /= 2*expected(1)) error stop
    write(line, *) ishftc(255, 4, size)
    read(line, *) i
    if (i /= expected(2)) error stop
    write(line, *) cmplx(1.0, y)
    read(line, *) z
    if (z /= cmplx(1.0, real(expected(3)))) error stop
    if (cmplx(1.0, y) + 1.0 /= cmplx(2.0, real(expected(3)))) error stop
end subroutine
subroutine check_openmp(back, size, y, expected)
    logical, intent(in), optional :: back
    integer(8), intent(in), optional :: size
    real, intent(in), optional :: y
    integer, intent(in) :: expected(3)
    character(6) :: t(4)
    character(40) :: line(4)
    integer :: k, a(4), b(4), c(4)
    complex :: z(4), w
    t = "abcabc"
    !$omp parallel do
    do k = 1, 4
        a(k) = index(t(k), "b", back) + scan(t(k), "b", back)
        b(k) = verify(t(k), "b", back)
        c(k) = ishftc(255, 4, size) + 1
        z(k) = cmplx(1.0, y) + 1.0
        write(line(k), *) cmplx(1.0, y)
    end do
    !$omp end parallel do
    if (any(a /= 2*expected(1))) error stop
    if (any(b /= merge(1, 6, expected(1) == 2))) error stop
    if (any(c /= expected(2) + 1)) error stop
    if (any(z /= cmplx(2.0, real(expected(3))))) error stop
    do k = 1, 4
        read(line(k), *) w
        if (w /= cmplx(1.0, real(expected(3)))) error stop
    end do
end subroutine
end module

program optional_intrinsic_arg_02
use optional_intrinsic_arg_02_mod
implicit none
logical, allocatable :: ba
integer(8), allocatable :: na
real, allocatable :: ra
logical, pointer :: bp
integer(8), pointer :: np
real, pointer :: rp
! ishftc(255, 4) is 4080, ishftc(255, 4, 8) is 255
allocate(ba, na, ra, bp, np, rp)
ba = .true.; na = 8; ra = 2.0
bp = .true.; np = 8; rp = 2.0
call check_allocatable(expected=[2, 4080, 0])
call check_allocatable(ba, na, ra, [5, 255, 2])
call check_pointer(expected=[2, 4080, 0])
call check_pointer(bp, np, rp, [5, 255, 2])
call check_openmp(expected=[2, 4080, 0])
call check_openmp(.true., 8_8, 2.0, [5, 255, 2])
call check_openmp(.false., 32_8, 3.0, [2, 4080, 3])
deallocate(bp, np, rp)
print *, "ok"
end program
