submodule (submodule_68_m2) submodule_68_t
    use submodule_68_r
    use submodule_68_q
    implicit none
contains
    module procedure t_step
        r = r_bump()
        q = q_bump()
    end procedure

    module procedure t_q_total
        n = q_total
    end procedure
end submodule
