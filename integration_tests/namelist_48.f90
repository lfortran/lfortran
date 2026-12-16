program namelist_48
    implicit none
    real(8) :: x, y, z, w, a, b, c, d, e, f, g, h
    real(8) :: arr8(2)
    real(4) :: rx, ry, rz, rw, ra, rb, rc, rd, re, rf
    real(4) :: arr4(2)
    complex(4) :: c4
    complex(8) :: c8, c8_sp
    character(len=256) :: s
    integer :: u
    namelist /nml8/ x, y, z, w, a, b, c, d, e, f, g, h, arr8, c8, c8_sp
    namelist /nml4/ rx, ry, rz, rw, ra, rb, rc, rd, re, rf, arr4, c4

    ! 1. Namelist READ from internal string (real(8) and complex(8))
    s = "&nml8 x=1.D-7, y=1.d-8, z=1.E-6, w=2.D+3, a=1.D3, b=1D-7, " // &
        "c=.5D-3, d=0.7D0, e=1.q-2, f=1Q2, g=1.-3, h=-1.D-7, " // &
        "arr8=2*1.D-7, c8=(1.D-7,2.d-8), c8_sp=( 1.q-2 , -3.Q+1 ) /"
    read(s, nml=nml8)
    if (abs(x - 1.0d-7) > 1.0d-14) error stop 1
    if (abs(y - 1.0d-8) > 1.0d-15) error stop 2
    if (abs(z - 1.0d-6) > 1.0d-13) error stop 3
    if (abs(w - 2.0d+3) > 1.0d-10) error stop 4
    if (abs(a - 1.0d+3) > 1.0d-10) error stop 5
    if (abs(b - 1.0d-7) > 1.0d-14) error stop 6
    if (abs(c - 0.5d-3) > 1.0d-10) error stop 7
    if (abs(d - 0.7d0) > 1.0d-14) error stop 8
    if (abs(e - 1.0d-2) > 1.0d-14) error stop 9
    if (abs(f - 1.0d+2) > 1.0d-11) error stop 10
    if (abs(g - 1.0d-3) > 1.0d-14) error stop 11
    if (abs(h - (-1.0d-7)) > 1.0d-14) error stop 12
    if (abs(arr8(1) - 1.0d-7) > 1.0d-14) error stop 13
    if (abs(arr8(2) - 1.0d-7) > 1.0d-14) error stop 14
    if (abs(real(c8) - 1.0d-7) > 1.0d-14) error stop 15
    if (abs(aimag(c8) - 2.0d-8) > 1.0d-15) error stop 16
    if (abs(real(c8_sp) - 1.0d-2) > 1.0d-14) error stop 17
    if (abs(aimag(c8_sp) - (-3.0d+1)) > 1.0d-12) error stop 18

    ! 2. Namelist READ from external file (Quantum ESPRESSO style)
    x = 0.0d0; y = 0.0d0; z = 0.0d0; w = 0.0d0
    open(newunit=u, status="scratch")
    write(u, '(A)') "&nml8"
    write(u, '(A)') "  x = 1.D-7,"
    write(u, '(A)') "  y = 1.d-8,"
    write(u, '(A)') "  z = 1.E-6,"
    write(u, '(A)') "  w = 2.D+3,"
    write(u, '(A)') "/"
    rewind(u)
    read(u, nml=nml8)
    close(u)
    if (abs(x - 1.0d-7) > 1.0d-14) error stop 19
    if (abs(y - 1.0d-8) > 1.0d-15) error stop 20
    if (abs(z - 1.0d-6) > 1.0d-13) error stop 21
    if (abs(w - 2.0d+3) > 1.0d-10) error stop 22

    ! 3. Namelist READ for real(4) and complex(4)
    s = "&nml4 rx=1.D-7, ry=1.d-8, rz=1.e-6, rw=2.D+3, ra=1.D3, " // &
        "rb=1D-7, rc=.5D-3, rd=0.7D0, re=1q2, rf=1.-3, " // &
        "arr4=1d1,2d2, c4=(1d1,2D2) /"
    read(s, nml=nml4)
    if (abs(rx - 1.0e-7) > 1.0e-12) error stop 23
    if (abs(ry - 1.0e-8) > 1.0e-13) error stop 24
    if (abs(rz - 1.0e-6) > 1.0e-11) error stop 25
    if (abs(rw - 2.0e+3) > 1.0e-3) error stop 26
    if (abs(ra - 1.0e+3) > 1.0e-3) error stop 27
    if (abs(rb - 1.0e-7) > 1.0e-12) error stop 28
    if (abs(rc - 0.5e-3) > 1.0e-8) error stop 29
    if (abs(rd - 0.7e0) > 1.0e-6) error stop 30
    if (abs(re - 1.0e+2) > 1.0e-4) error stop 31
    if (abs(rf - 1.0e-3) > 1.0e-8) error stop 32
    if (abs(arr4(1) - 10.0) > 1.0e-5) error stop 33
    if (abs(arr4(2) - 200.0) > 1.0e-4) error stop 34
    if (abs(real(c4) - 10.0) > 1.0e-5) error stop 35
    if (abs(aimag(c4) - 200.0) > 1.0e-4) error stop 36

    ! 4. List-directed and formatted READ with D/d exponents
    s = "1.D-7 1.d-8 1.E-6 1.e-5 2.D+3 1.D3 1D-7 .5D-3 0.7D0"
    read(s, *) x, y, z, a, w, b, c, d, e
    if (abs(x - 1.0d-7) > 1.0d-14) error stop 37
    if (abs(y - 1.0d-8) > 1.0d-15) error stop 38
    if (abs(z - 1.0d-6) > 1.0d-13) error stop 39
    if (abs(a - 1.0d-5) > 1.0d-12) error stop 40
    if (abs(w - 2.0d+3) > 1.0d-10) error stop 41
    if (abs(b - 1.0d+3) > 1.0d-10) error stop 42
    if (abs(c - 1.0d-7) > 1.0d-14) error stop 43
    if (abs(d - 0.5d-3) > 1.0d-10) error stop 44
    if (abs(e - 0.7d0) > 1.0d-14) error stop 45

    s = "1.D-7 1.d-8 1.E-6 2.D+3"
    read(s, '(4(E5.0,1X))') x, y, z, w
    if (abs(x - 1.0d-7) > 1.0d-14) error stop 46
    if (abs(y - 1.0d-8) > 1.0d-15) error stop 47
    if (abs(z - 1.0d-6) > 1.0d-13) error stop 48
    if (abs(w - 2.0d+3) > 1.0d-10) error stop 49

    print *, "ok"
end program
