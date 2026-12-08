submodule (submodule_70_m) submodule_70_s
    implicit none
contains
    module procedure do_write_sub
        write(buf, "(DT)") a
    end procedure
end submodule
