! Substrings of a section of an array component of a named constant
module string_section_constant_03_mod
    implicit none
    type :: palette_t
        character(len=5) :: colors(3) = ["olive", "amber", "ivory"]
    end type
    type :: theme_t
        type(palette_t) :: palette
    end type
    type(palette_t), parameter :: palette = palette_t()
    ! for the executable statements: gfortran 16 changes a constant whose
    ! substrings are used in an initializer
    type(palette_t), parameter :: other = palette_t()
    type(theme_t), parameter :: theme = theme_t(palette_t(colors=["black", "white", "brown"]))
end module

program string_section_constant_03
    use string_section_constant_03_mod
    implicit none
    character(len=2), parameter :: tails(3) = palette%colors(:)(4:5)
    character(len=3), parameter :: heads(2) = palette%colors(3:1:-2)(1:3)
    character(len=1), parameter :: nested(3) = theme%palette%colors(:)(3:3)
    character(len=3) :: initial(2) = palette%colors(2:3)(1:3)
    character(len=3) :: x(3), y(3, 1)
    logical :: l(3)

    if (any(tails /= ["ve", "er", "ry"])) error stop 1
    if (any(heads /= ["ivo", "oli"])) error stop 2
    if (any(nested /= ["a", "i", "o"])) error stop 3
    if (any(initial /= ["amb", "ivo"])) error stop 4

    l = other%colors(:)(1:1) == "a"
    if (any(l .neqv. [.false., .true., .false.])) error stop 5
    x = other%colors(:)(1:2) // "-"
    if (any(x /= ["ol-", "am-", "iv-"])) error stop 6
    x = other%colors(:)(1:1) // other%colors(:)(4:5)
    if (any(x /= ["ove", "aer", "iry"])) error stop 7
    y = reshape(other%colors(:)(1:3), [3, 1])
    if (y(1, 1) /= "oli" .or. y(3, 1) /= "ivo") error stop 8
    if (any(ubound(other%colors(2:3)(1:2)) /= 2)) error stop 9
    print *, "ok"
end program
