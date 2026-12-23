program modules_108
    use modules_108_m2, only: modules_108_m1, run, set_val
    implicit none
    type(modules_108_m1) :: f
    integer :: x

    call run(x)
    call set_val(f, x)
    if (x /= 42 .or. f%val /= 42) error stop

    block
        use modules_108_m1, only: block_helper => helper
        integer :: z
        call block_helper(z)
        if (z /= 42) error stop
    end block

    print *, "ok"
end program
