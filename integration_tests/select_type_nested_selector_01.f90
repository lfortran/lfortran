! SELECT TYPE inside a type guard of another SELECT TYPE with the same
! selector name.
module select_type_nested_selector_01_mod
    implicit none
    type, abstract :: animal_t
        integer :: legs = 0
    end type
    type, extends(animal_t) :: bird_t
        integer :: wings = 2
    contains
        procedure :: name => bird_name
    end type
    type, extends(bird_t) :: duck_t
        integer :: ponds = 7
    contains
        procedure :: name => duck_name
    end type
    type, extends(bird_t) :: owl_t
        real, allocatable :: night(:)
    end type
    type, extends(animal_t) :: fish_t
        integer :: fins = 3
    end type
    type :: cage_t
        class(animal_t), allocatable :: inside
    end type
contains
    integer function bird_name(self)
        class(bird_t), intent(in) :: self
        bird_name = 1000*self%wings
    end function

    integer function duck_name(self)
        class(duck_t), intent(in) :: self
        duck_name = 2000*self%ponds
    end function

    integer function code(a)
        class(animal_t), intent(in) :: a
        code = -1
        select type (a)
        class is (bird_t)
            code = a%wings
            select type (a)
            class is (duck_t)
                code = code + 10*a%ponds + a%legs + a%name()
            type is (owl_t)
                code = code + 100*size(a%night)
            class is (bird_t)
                code = code + a%wings + a%name()
            end select
            ! The name has the type of the outer guard again
            code = code + a%wings
        type is (fish_t)
            code = a%fins
        end select
    end function

    subroutine change(a)
        class(animal_t), intent(inout) :: a
        select type (a)
        class is (bird_t)
            select type (a)
            type is (duck_t)
                a%ponds = a%ponds + 1
                a%legs = 5
                a%wings = 4
            class default
                a%legs = 9
                a%wings = 6
            end select
        end select
    end subroutine

    integer function depth(a) result(d)
        class(*), intent(in) :: a
        d = 0
        select type (a)
        class is (animal_t)
            d = 1
            select type (a)
            class is (bird_t)
                d = 2
                select type (a)
                class is (duck_t)
                    d = 3 + a%ponds
                end select
            end select
        type is (integer)
            d = -a
        end select
    end function
end module

program select_type_nested_selector_01
    use select_type_nested_selector_01_mod
    implicit none
    type(duck_t) :: duck
    type(bird_t) :: bird
    type(owl_t) :: owl
    type(fish_t) :: fish
    type(cage_t) :: cage

    allocate(owl%night(3))
    duck%legs = 1
    if (code(duck) /= 2 + 70 + 1 + 14000 + 2) error stop 1
    if (code(bird) /= 2 + 2 + 2000 + 2) error stop 2
    if (code(owl) /= 2 + 300 + 2) error stop 3
    if (code(fish) /= 3) error stop 4

    call change(duck)
    if (duck%ponds /= 8 .or. duck%legs /= 5 .or. duck%wings /= 4) error stop 5
    call change(bird)
    if (bird%legs /= 9 .or. bird%wings /= 6) error stop 6
    call change(fish)
    if (fish%legs /= 0) error stop 7

    if (depth(duck) /= 11) error stop 8
    if (depth(owl) /= 2) error stop 9
    if (depth(fish) /= 1) error stop 10
    if (depth(5) /= -5) error stop 11

    allocate(cage%inside, source=duck)
    if (code(cage%inside) /= 4 + 80 + 5 + 16000 + 4) error stop 12
    call change(cage%inside)
    if (depth(cage%inside) /= 12) error stop 13
    print *, "ok"
end program
