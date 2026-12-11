submodule (separate_compilation_nameless_enum_02_a:ne02_sub) ne02_child
    implicit none
contains
    module integer function get_vals_ne02()
        get_vals_ne02 = red_ab * 1000 + red + green
    end function get_vals_ne02
end submodule ne02_child
