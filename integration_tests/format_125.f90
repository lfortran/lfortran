program format_125
    ! Fortran numeric I/O must follow Fortran DECIMAL= / DP / DC semantics
    ! independently of the active C LC_NUMERIC locale (issue #20016).
    use iso_c_binding, only: c_int, c_float, c_double
    implicit none

    interface
        function format_125_set_comma_locale() bind(c) result(ok)
            import c_int
            integer(c_int) :: ok
        end function
        subroutine format_125_restore_c_locale() bind(c)
        end subroutine
    end interface

    integer(c_int) :: has_comma_locale
    character(len=80) :: buf
    real(c_double) :: x, y
    real(c_float) :: r4
    complex(c_double) :: z
    integer :: u

    has_comma_locale = format_125_set_comma_locale()

    ! 1. Issue #20016: G0.12 with explicit DECIMAL='POINT' and default DECIMAL
    write(buf, '(g0.12)', decimal='point') 24.0_c_double
    if (trim(buf) /= '24.0000000000') error stop 'g0.12 decimal=point'

    write(buf, '(g0.12)') 24.0_c_double
    if (trim(buf) /= '24.0000000000') error stop 'g0.12 default decimal'

    write(buf, '(g0.12)', decimal='comma') 24.0_c_double
    if (trim(buf) /= '24,0000000000') error stop 'g0.12 decimal=comma'

    ! 2. F, E, ES, EN, D, G edit descriptors under default POINT and COMMA modes
    write(buf, '(f8.3)') 24.5_c_double
    if (trim(buf) /= '  24.500') error stop 'f8.3 default'

    write(buf, '(f8.3)', decimal='point') 24.5_c_double
    if (trim(buf) /= '  24.500') error stop 'f8.3 point'

    write(buf, '(f8.3)', decimal='comma') 24.5_c_double
    if (trim(buf) /= '  24,500') error stop 'f8.3 comma'

    write(buf, '(e12.4)') 1.5_c_double
    if (index(buf, '.') == 0 .or. index(buf, ',') /= 0) error stop 'e12.4 default'

    write(buf, '(es12.4)') 1.5_c_double
    if (index(buf, '.') == 0 .or. index(buf, ',') /= 0) error stop 'es12.4 default'

    write(buf, '(en12.4)') 1234.5_c_double
    if (index(buf, '.') == 0 .or. index(buf, ',') /= 0) error stop 'en12.4 default'

    write(buf, '(en12.4)', decimal='comma') 1234.5_c_double
    if (index(buf, ',') == 0 .or. index(buf, '.') /= 0) error stop 'en12.4 comma'

    write(buf, '(d12.4)') 1.5_c_double
    if (index(buf, '.') == 0 .or. index(buf, ',') /= 0) error stop 'd12.4 default'

    write(buf, '(g12.4)') 1.5_c_double
    if (index(buf, '.') == 0 .or. index(buf, ',') /= 0) error stop 'g12.4 default'

    ! 3. Inline DC / DP edit descriptors
    write(buf, '(f6.2,1x,dc,f6.2,1x,dp,f6.2)') 1.5_c_double, 1.5_c_double, 1.5_c_double
    if (trim(buf) /= '  1.50   1,50   1.50') error stop 'dc/dp descriptors'

    ! 4. real(4) formatted output
    write(buf, '(f6.2)') 3.25_c_float
    if (trim(buf) /= '  3.25') error stop 'real4 f6.2'

    ! 5. List-directed output (default POINT vs COMMA)
    write(buf, *) 1.5_c_double
    if (index(buf, '.') == 0 .or. index(buf, ',') /= 0) error stop 'list-directed default'

    write(buf, *, decimal='comma') 1.5_c_double
    if (index(buf, ',') == 0 .or. index(buf, '.') /= 0) error stop 'list-directed comma'

    ! 6. Formatted and list-directed internal READ
    x = 0.0_c_double
    buf = '24.5'
    read(buf, '(f6.1)') x
    if (abs(x - 24.5_c_double) > 1.0e-12_c_double) error stop 'formatted read default'

    x = 0.0_c_double
    buf = '24.5'
    read(buf, '(f6.1)', decimal='point') x
    if (abs(x - 24.5_c_double) > 1.0e-12_c_double) error stop 'formatted read point'

    x = 0.0_c_double
    buf = '24,5'
    read(buf, '(f6.1)', decimal='comma') x
    if (abs(x - 24.5_c_double) > 1.0e-12_c_double) error stop 'formatted read comma'

    x = 0.0_c_double
    buf = '24.5'
    read(buf, *) x
    if (abs(x - 24.5_c_double) > 1.0e-12_c_double) error stop 'list-directed read default'

    x = 0.0_c_double
    y = 0.0_c_double
    buf = '24,5; 1,25'
    read(buf, *, decimal='comma') x, y
    if (abs(x - 24.5_c_double) > 1.0e-12_c_double .or. &
        abs(y - 1.25_c_double) > 1.0e-12_c_double) error stop 'list-directed read comma'

    r4 = 0.0_c_float
    buf = '3.25'
    read(buf, *) r4
    if (abs(r4 - 3.25_c_float) > 1.0e-6_c_float) error stop 'list-directed read real4'

    z = (0.0_c_double, 0.0_c_double)
    buf = '(1.5, 2.25)'
    read(buf, *) z
    if (abs(real(z) - 1.5_c_double) > 1.0e-12_c_double .or. &
        abs(aimag(z) - 2.25_c_double) > 1.0e-12_c_double) error stop 'list-directed read complex'

    ! 7. External file OPEN / WRITE / READ
    open(newunit=u, file='format_125_data.txt', status='replace', decimal='point')
    write(u, '(g0.12)') 24.0_c_double
    write(u, '(f8.3)', decimal='comma') 12.75_c_double
    close(u)

    open(newunit=u, file='format_125_data.txt', status='old', decimal='point')
    read(u, '(a)') buf
    if (trim(buf) /= '24.0000000000') error stop 'external file point write'
    read(u, '(f8.3)', decimal='comma') x
    if (abs(x - 12.75_c_double) > 1.0e-12_c_double) error stop 'external file comma read'
    close(u, status='delete')

    call format_125_restore_c_locale()
    print '(a,i0)', 'OK comma_locale=', has_comma_locale
end program
