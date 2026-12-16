module template_block_01_m
    implicit none

    template block_tmpl {T}
        deferred type :: T
    contains
        integer function run_block(x, mode) result(r)
            type(T), intent(in) :: x
            integer, intent(in) :: mode
            integer :: base
            base = 10
            r = 0
            outer: block
                integer :: tmp
                tmp = base + mode
                if (mode == 1) exit outer
                inner: block
                    integer :: extra
                    extra = tmp * 2
                    r = extra
                end block inner
                if (mode == 2) return
                r = r + 1
            end block outer
            r = r + 5
        end function
    end template

end module template_block_01_m

program template_block_01
    use template_block_01_m
    implicit none
    instantiate block_tmpl {integer}, only: run_i => run_block
    instantiate block_tmpl {real}, only: run_r => run_block

    if (run_i(0, 1) /= 5) error stop 1
    if (run_i(0, 2) /= 24) error stop 2
    if (run_i(0, 3) /= 32) error stop 3
    if (run_r(0.0, 1) /= 5) error stop 4
    if (run_r(0.0, 2) /= 24) error stop 5
    if (run_r(0.0, 3) /= 32) error stop 6
end program template_block_01
