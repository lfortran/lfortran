program intrinsics_conjg_01
    implicit none
    complex(4), target :: x4
    complex(4), pointer :: p4
    complex(4), allocatable :: s4
    complex(4) :: c4

    complex(8), target :: x8
    complex(8), pointer :: p8
    complex(8), allocatable :: s8
    complex(8) :: c8

    x4 = (1.5_4, -2.5_4)
    p4 => x4
    allocate(s4)
    s4 = (3.5_4, 4.5_4)

    associate (u4 => x4)
        c4 = conjg(u4)
    end associate
    if (abs(c4 - (1.5_4, 2.5_4)) > 1.0e-6_4) error stop

    c4 = conjg(p4)
    if (abs(c4 - (1.5_4, 2.5_4)) > 1.0e-6_4) error stop

    c4 = conjg(s4)
    if (abs(c4 - (3.5_4, -4.5_4)) > 1.0e-6_4) error stop

    associate (ua4 => s4)
        c4 = conjg(ua4)
    end associate
    if (abs(c4 - (3.5_4, -4.5_4)) > 1.0e-6_4) error stop

    x8 = (1.0_8, 2.0_8)
    p8 => x8
    allocate(s8)
    s8 = (-5.25_8, 6.75_8)

    associate (u8 => x8)
        c8 = conjg(u8)
    end associate
    if (abs(c8 - (1.0_8, -2.0_8)) > 1.0e-12_8) error stop

    c8 = conjg(p8)
    if (abs(c8 - (1.0_8, -2.0_8)) > 1.0e-12_8) error stop

    c8 = conjg(s8)
    if (abs(c8 - (-5.25_8, -6.75_8)) > 1.0e-12_8) error stop

    associate (ua8 => s8)
        c8 = conjg(ua8)
    end associate
    if (abs(c8 - (-5.25_8, -6.75_8)) > 1.0e-12_8) error stop

    deallocate(s4, s8)
end program intrinsics_conjg_01
