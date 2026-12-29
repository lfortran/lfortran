program format_wide_field_01
! Formatted output of numbers in wide fields and with many digits. The runtime
! formatted into buffers of fixed size (100 characters in G editing), and wrote
! past their end or lost digits.
use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_negative_inf
implicit none
integer, parameter :: dp = kind(1.0d0), qp = selected_real_kind(33)
integer, parameter :: widths(7) = [99, 100, 101, 104, 150, 300, 2000]
character(4100) :: s
character(40) :: f
integer :: i, w

do i = 1, size(widths)
    w = widths(i)
    ! G editing: the fixed form ends with four blanks
    f = fmt('G', w, '.3')
    write(s, f) 1.5, '|'
    call check('1.50    ')
    write(s, f) -1.5_dp, '|'
    call check('-1.50    ')
    write(s, f) 1.5_qp, '|'
    call check('1.50    ')
    write(s, f) 0.0_dp, '|'
    call check('0.00    ')
    write(s, f) 1.5e30, '|'
    call check('0.150E+31')
    write(s, f) -1.5e30_dp, '|'
    call check('-0.150E+31')
    write(s, f) 1.5e30_qp, '|'
    call check('0.150E+31')
    write(s, fmt('G', w, '.3E3')) 1.5_dp, '|'
    call check('1.50     ')
    write(s, fmt('G', w, '.3E3')) 1.5e30_dp, '|'
    call check('0.150E+031')
    write(s, fmt('2P,G', w, '.3')) 1.5e30_dp, '|'
    call check('15.00E+29')
    write(s, fmt('-1P,G', w, '.3')) 1.5e30_dp, '|'
    call check('0.015E+32')
    write(s, fmt('SP,G', w, '.3')) 1.5e30_dp, '|'
    call check('+0.150E+31')
    write(s, fmt('DC,G', w, '.3')) 1.5_dp, '|'
    call check('1,50    ')
    ! the position of these in the field is not checked (#19035)
    write(s, f) ieee_value(1.0_dp, ieee_quiet_nan), '|'
    if (s(w+1:) /= '|' .or. adjustl(s(:w)) /= 'NaN') error stop 1
    write(s, f) ieee_value(1.0, ieee_negative_inf), '|'
    if (s(w+1:) /= '|' .or. adjustl(s(:w)) /= '-Infinity') error stop 2
    ! complex: two fields
    write(s, fmt('2G', w, '.3')) (1.5_dp, -2.0e30_dp), '|'
    if (s(:w) /= repeat(' ', w-8)//'1.50    ') error stop 3
    s = s(w+1:)
    call check('-0.200E+31')
    ! an integer
    write(s, f) -12345, '|'
    call check('-12345')

    ! the other edit descriptors
    write(s, fmt('E', w, '.3')) -1.5e30_dp, '|'
    call check('-0.150E+31')
    write(s, fmt('D', w, '.3')) 1.5e30_dp, '|'
    call check('0.150D+31')
    write(s, fmt('ES', w, '.3')) 1.5e30, '|'
    call check('1.500E+30')
    write(s, fmt('EN', w, '.3')) 1.5e31_dp, '|'
    call check('15.000E+30')
    write(s, fmt('-1P,E', w, '.3')) 1.5e30_dp, '|'
    call check('0.015E+32')
    write(s, fmt('F', w, '.3')) -1.5_dp, '|'
    call check('-1.500')
    write(s, fmt('I', w, '')) -12345, '|'
    call check('-12345')
    write(s, fmt('L', w, '')) .true., '|'
    call check('T')
    ! leading zeros up to m digits, in Bw.m, Ow.m, Zw.m and Iw.m
    write(s, fmt('B', w, '.90')) 5, '|'
    call check(repeat('0', 87)//'101')
    write(s, fmt('O', w, '.90')) 8, '|'
    call check(repeat('0', 88)//'10')
    write(s, fmt('Z', w, '.90')) 255, '|'
    call check(repeat('0', 88)//'FF')
    write(s, fmt('I', w, '.90')) 12, '|'
    call check(repeat('0', 88)//'12')
end do

! many digits: 1.5 is exact, so zeros follow
w = 2000
write(s, fmt('G', w, '.900')) 1.5_dp, '|'
call check('1.5'//repeat('0', 898)//'    ')
write(s, fmt('G', w, '.900')) 2.0_dp**(-10), '|'
call check('0.9765625'//repeat('0', 893)//'E-03')
write(s, fmt('E', w, '.900')) 1.5_dp, '|'
call check('0.15'//repeat('0', 898)//'E+01')
write(s, fmt('ES', w, '.900')) 1.5, '|'
call check('1.5'//repeat('0', 899)//'E+00')
write(s, fmt('EN', w, '.900')) 15.0_dp, '|'
call check('15.'//repeat('0', 900)//'E+00')
write(s, fmt('B', w, '.1990')) 5, '|'
call check(repeat('0', 1987)//'101')

! Bw.m without a width, and a field that is too narrow
write(s, '(B0.70,A)') 5, '|'
if (s /= repeat('0', 67)//'101|') error stop 5
write(s, '(B2.1,A)') 5, '|'
if (s /= '**|') error stop 6
print *, "ok"

contains

    function fmt(edit, w, rest) result(r)
        character(*), intent(in) :: edit, rest
        integer, intent(in) :: w
        character(40) :: r
        write(r, '(2A,I0,2A)') '(', edit, w, rest, ',A)'
    end function

    subroutine check(expected)
        character(*), intent(in) :: expected
        if (s /= repeat(' ', w - len(expected))//expected//'|') then
            print *, w, trim(adjustl(s)), ' / ', expected
            error stop 10
        end if
    end subroutine

end program
