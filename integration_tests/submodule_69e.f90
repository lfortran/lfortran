submodule (submodule_69_m:submodule_69_s1) submodule_69_s2
    use submodule_69_q
    implicit none
contains
    module procedure s2_value
        v = q_value() + k_twice()
    end procedure
end submodule
