submodule (submodule_64_m:submodule_64_s) submodule_64_s2
    implicit none
contains
    module procedure get_label
        if (s_helper() /= 2) error stop 5
        r = n_tag // "-s2"
    end procedure
end submodule
