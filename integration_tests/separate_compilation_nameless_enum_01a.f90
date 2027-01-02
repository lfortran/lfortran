module separate_compilation_nameless_enum_01a
    implicit none
    enum, bind(c)
        enumerator :: red = 1, green = 2
    end enum
    enum, bind(c)
        enumerator :: small = 10, large = 20
    end enum
end module separate_compilation_nameless_enum_01a
