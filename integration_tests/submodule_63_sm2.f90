submodule (submodule_63_m:submodule_63_sm) submodule_63_sm2
contains
    module subroutine set_arr(v)
        integer, intent(in) :: v
        arr(1:3) = v
    end subroutine
end submodule
