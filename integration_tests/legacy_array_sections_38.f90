module legacy_array_sections_38_mod
    implicit none
    type :: crop_t
        real, pointer :: pm(:) => null()
    end type crop_t
contains
    subroutine set_one(x)
        real, intent(inout) :: x(1)
        x(1) = 42.0
    end subroutine set_one
end module legacy_array_sections_38_mod

program legacy_array_sections_38
    use legacy_array_sections_38_mod
    implicit none
    type(crop_t) :: c
    allocate(c%pm(4))
    c%pm = 0.0
    associate(pm => c%pm)
        call set_one(pm(2))
    end associate
    print *, c%pm
    if (abs(c%pm(2) - 42.0) > 1.0e-6) error stop
    if (abs(c%pm(1)) > 1.0e-6 .or. abs(c%pm(3)) > 1.0e-6) error stop
    deallocate(c%pm)
end program legacy_array_sections_38
