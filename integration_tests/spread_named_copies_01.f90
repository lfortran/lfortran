! The copies of a constant are counted by a named constant of another module,
! in a module that is read back from its module file.
program spread_named_copies_01
    use spread_named_copies_01_work, only: totals
    implicit none
    real :: s(3), a(3,2)
    call totals(s, a)
    if (any(s /= 2.0)) error stop 1
    if (any(a(:,1) /= 1.0)) error stop 2
    if (any(a(:,2) /= 5.0)) error stop 3
    print *, sum(s), sum(a)
end program spread_named_copies_01
