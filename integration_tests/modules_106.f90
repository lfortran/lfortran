program modules_106
    use modules_106_m1, only: use_nested_block, use_block_assoc, use_local_pdt
    implicit none
    integer :: r1, r2, r3
    call use_nested_block(r1)
    call use_block_assoc(r2)
    call use_local_pdt(r3)
    if (r1 /= 7) error stop
    if (r2 /= 15) error stop
    if (r3 /= 42) error stop
    print *, r1, r2, r3
end program modules_106
