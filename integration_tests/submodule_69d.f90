submodule (submodule_69_m) submodule_69_s1
    use submodule_69_k
    implicit none
contains
    module procedure s1_value
        v = k_twice()
    end procedure
end submodule
