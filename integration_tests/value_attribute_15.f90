! An element of an array passed to an array dummy argument with the VALUE
! attribute (sequence association)
subroutine value_attribute_15_check(a)
    implicit none
    character(2), value :: a(2)
    if (a(1) /= "cd" .or. a(2) /= "ef") error stop 1
end subroutine

program value_attribute_15
    implicit none
    interface
        subroutine value_attribute_15_check(a)
            character(2), value :: a(2)
        end subroutine
    end interface
    character(2) :: c(3)
    c = ["ab", "cd", "ef"]
    call value_attribute_15_check(c(2))
end program
