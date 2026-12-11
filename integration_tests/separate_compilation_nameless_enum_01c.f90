module separate_compilation_nameless_enum_01c
    use separate_compilation_nameless_enum_01a, only: red, green, small, large
    use separate_compilation_nameless_enum_01b, only: red2 => red, blue
    implicit none
    enum, bind(c)
        enumerator :: own_val = 42
    end enum
contains
    integer function get_sum()
        get_sum = red + green + small + large + red2 + blue + own_val
    end function get_sum
end module separate_compilation_nameless_enum_01c
