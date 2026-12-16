program format_126
    ! Scale factor kP directly followed by a repeated F/E/EN/ES/D/G edit
    ! descriptor without a comma (F2018 13.2.1 R1303 / C1302, #20057)
    implicit none
    integer, parameter :: dp = kind(1.0d0)
    real(dp) :: a(2), b(6), c(2)
    character(len=38) :: s38
    character(len=76) :: s76
    character(len=20) :: s20
    integer :: u, ios

    ! Single-record READ with (1p4e19.11) for 2 elements
    s38 = "  1.20000000000E+00  3.40000000000E+00"
    a = 0.0_dp
    read(s38, "(1p4e19.11)", iostat=ios) a
    if (ios /= 0) error stop 1
    if (abs(a(1) - 1.2_dp) > 1.0e-10_dp .or. abs(a(2) - 3.4_dp) > 1.0e-10_dp) error stop 2

    ! Single-record READ with (1p4e19.11) via FORMAT statement
    a = 0.0_dp
    read(s38, 100, iostat=ios) a
    if (ios /= 0) error stop 3
    if (abs(a(1) - 1.2_dp) > 1.0e-10_dp .or. abs(a(2) - 3.4_dp) > 1.0e-10_dp) error stop 4

    ! Single-record WRITE and READ of 4 elements with (1p4e19.11)
    write(s76, "(1p4e19.11)", iostat=ios) 1.5_dp, -2.5_dp, 3.25_dp, 4.75_dp
    if (ios /= 0) error stop 5
    b = 0.0_dp
    read(s76, "(1p4e19.11)", iostat=ios) b(1:4)
    if (ios /= 0) error stop 6
    if (any(abs(b(1:4) - [1.5_dp, -2.5_dp, 3.25_dp, 4.75_dp]) > 1.0e-10_dp)) error stop 7

    ! Multi-record WRITE and READ with (1p4e19.11)
    b = [1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp]
    open(newunit=u, status="scratch")
    write(u, "(1p4e19.11)", iostat=ios) b
    if (ios /= 0) error stop 8
    rewind(u)
    b = 0.0_dp
    read(u, "(1p4e19.11)", iostat=ios) b
    close(u)
    if (ios /= 0) error stop 9
    if (any(abs(b - [1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp]) > 1.0e-10_dp)) error stop 10

    ! Signed and zero scale factors without comma before repeated descriptors
    a = 0.0_dp
    read(s38, "(-1p2e19.11)", iostat=ios) a
    if (ios /= 0) error stop 11
    if (abs(a(1) - 1.2_dp) > 1.0e-10_dp .or. abs(a(2) - 3.4_dp) > 1.0e-10_dp) error stop 12

    a = 0.0_dp
    read(s38, "(+1p2e19.11)", iostat=ios) a
    if (ios /= 0) error stop 13
    if (abs(a(1) - 1.2_dp) > 1.0e-10_dp .or. abs(a(2) - 3.4_dp) > 1.0e-10_dp) error stop 14

    a = 0.0_dp
    read(s38, "(0p2e19.11)", iostat=ios) a
    if (ios /= 0) error stop 15
    if (abs(a(1) - 1.2_dp) > 1.0e-10_dp .or. abs(a(2) - 3.4_dp) > 1.0e-10_dp) error stop 16

    ! Repeated F, D, G, ES, EN descriptors after kP without comma
    s20 = "     12.00     34.00"
    c = 0.0_dp
    read(s20, "(1p2f10.2)", iostat=ios) c
    if (ios /= 0) error stop 17
    if (abs(c(1) - 1.2_dp) > 1.0e-10_dp .or. abs(c(2) - 3.4_dp) > 1.0e-10_dp) error stop 18

    a = 0.0_dp
    read(s38, "(1p2d19.11)", iostat=ios) a
    if (ios /= 0) error stop 19
    if (abs(a(1) - 1.2_dp) > 1.0e-10_dp .or. abs(a(2) - 3.4_dp) > 1.0e-10_dp) error stop 20

    a = 0.0_dp
    read(s38, "(1p2g19.11)", iostat=ios) a
    if (ios /= 0) error stop 21
    if (abs(a(1) - 1.2_dp) > 1.0e-10_dp .or. abs(a(2) - 3.4_dp) > 1.0e-10_dp) error stop 22

    a = 0.0_dp
    read(s38, "(1p2es19.11)", iostat=ios) a
    if (ios /= 0) error stop 23
    if (abs(a(1) - 1.2_dp) > 1.0e-10_dp .or. abs(a(2) - 3.4_dp) > 1.0e-10_dp) error stop 24

    a = 0.0_dp
    read(s38, "(1p2en19.11)", iostat=ios) a
    if (ios /= 0) error stop 25
    if (abs(a(1) - 1.2_dp) > 1.0e-10_dp .or. abs(a(2) - 3.4_dp) > 1.0e-10_dp) error stop 26

100 format(1p4e19.11)
end program
