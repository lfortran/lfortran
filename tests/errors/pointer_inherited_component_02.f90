program pointer_inherited_component_02
    implicit none
    type :: wave_t
        complex(8) :: amplitude = (1, 2)
    end type
    type, extends(wave_t) :: damped_wave_t
        real(8) :: decay = 0
    end type
    type(damped_wave_t), target :: waves(3)
    complex(8), pointer :: z(:)
    z => waves(3:1:-1)%amplitude
    print *, z
end program
