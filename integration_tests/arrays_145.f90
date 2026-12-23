program arrays_145
    use arrays_145_defs, only: n, m, length
    use arrays_145_user, only: total, check_sizes
    use arrays_145_other_defs, only: other_length => length
    implicit none
    real(8) :: x(3)
    n = 3
    m = 2
    x = [1.0d0, 2.0d0, 4.0d0]
    ! arrays_145_spec_a.f90 is linked: (1 + 2)*(1 + 2 + 4)
    if (abs(total(x) - 21.0d0) > 1.0d-12) error stop 1
    ! The bounds of the results are different variables with the same name
    length = 4
    other_length = 5
    call check_sizes()
end program arrays_145
