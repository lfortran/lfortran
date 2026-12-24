program format_exponent_form_01
! The exponent has the same forms in E, EN, ES, D and G editing: without Ee a
! three-digit exponent has no letter, and with Ee an exponent of more than e
! digits, positive or negative, fills the field with asterisks.
implicit none
integer, parameter :: sp = kind(1.0), dp = kind(1.0d0)
integer, parameter :: qp = selected_real_kind(33)
character(16) :: s

! without Ee: three digits and no letter
call check('(EN12.3)', 1.0e300_dp, '   1.000+300')
call check('(EN12.3)', -2.5e-300_dp, '  -2.500-300')
call check('(EN12.3)', huge(1.0_dp), ' 179.769+306')
call check('(EN8.1)', -2.5e-300_dp, '-2.5-300')
call check('(EN7.1)', -2.5e-300_dp, '*******')
call check('(SP,EN12.3)', 9.99996e-100_dp, '+999.996-102')
call check('(DC,EN12.3)', 1.0e300_dp, '   1,000+300')
call check('(G12.3)', 1.0e300_dp, '   0.100+301')
call check('(G12.3)', -2.5e-300_dp, '  -0.250-299')
call check('(G9.3)', 1.0e300_dp, '0.100+301')
call check('(G9.3)', -2.5e-300_dp, '-.250-299')
call check('(SP,G12.3)', 1.0e300_dp, '  +0.100+301')
call check('(DC,G12.3)', 1.0e300_dp, '   0,100+301')
call check('(1P,G12.3)', 1.0e300_dp, '   1.000+300')

! a rounding carry brings the exponent to three digits
call check('(EN10.1)', 999.96e99_dp, '   1.0+102')
call check('(G10.3)', 9.996e98_dp, ' 0.100+100')

! two digits: the letter stays
call check('(EN12.3)', 9.96e99_dp, '   9.960E+99')
call check('(EN12.3)', 1.0e-99_dp, '   1.000E-99')
call check('(G12.3)', 1.0e98_dp, '   0.100E+99')
write(s, '(G12.3)') 1.0e30_sp
if (s /= '   0.100E+31') error stop 1

! fixed-point output of G editing is unchanged
call check('(G12.3)', 1.5_dp, '    1.50    ')
call check('(G12.3)', 0.0_dp, '    0.00    ')
call check('(G12.3E3)', 1.5_dp, '   1.50     ')

! with Ee: the letter stays, and the exponent must fit into e digits
call check('(EN12.3E3)', 1.0e300_dp, '  1.000E+300')
call check('(EN12.3E4)', 1.0e300_dp, ' 1.000E+0300')
call check('(EN12.3E2)', 1.0e300_dp, '************')
call check('(EN12.3E1)', 1.0e9_dp, '    1.000E+9')
call check('(EN12.3E1)', 1.0e12_dp, '************')
call check('(G12.3E3)', 1.0e300_dp, '  0.100E+301')
call check('(G12.3E2)', 1.0e300_dp, '************')
call check('(G12.3E1)', 1.0e8_dp, '    0.100E+9')
call check('(G12.3E1)', 1.0e9_dp, '************')
call check('(E12.3E2)', 1.0e-300_dp, '************')
call check('(ES12.3E2)', 1.0e-300_dp, '************')
call check('(D12.3)', 1.0e-300_dp, '   0.100-299')
call check('(E12.3E1)', 1.0e-10_dp, '    0.100E-9')
call check('(ES12.3E1)', 1.0e-10_dp, '************')
call check('(ES12.3E3)', 1.0e-300_dp, '  1.000E-300')
call check('(EN12.3E2)', 1.0e-300_dp, '************')
call check('(G12.3E2)', 1.0e-300_dp, '************')

! real(16)
write(s, '(EN12.3)') -1.0e200_qp
if (s /= '-100.000+198') error stop 3
write(s, '(EN12.3)') 1.0e-300_qp
if (s /= '   1.000-300') error stop 4
write(s, '(EN12.3E3)') 1.0e300_qp
if (s /= '  1.000E+300') error stop 5
write(s, '(EN12.3E0)') 1.0e300_qp
if (s /= '  1.000E+300') error stop 8
write(s, '(EN12.3)') 1.0e99_qp
if (s /= '   1.000E+99') error stop 6
write(s, '(G12.3)') 1.0e300_qp
if (s /= '   0.100+301') error stop 7
print *, "ok"

contains

    subroutine check(fmt, x, expected)
        character(*), intent(in) :: fmt, expected
        real(dp), intent(in) :: x
        character(16) :: r
        write(r, fmt) x
        if (r /= expected) then
            print *, fmt, ' [', r, '] [', expected, ']'
            error stop 2
        end if
    end subroutine

end program
