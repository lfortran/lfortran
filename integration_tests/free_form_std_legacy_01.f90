program free_form_std_legacy_01
    ! An explicit --fixed-form=false overrides the fixed form of
    ! --std=legacy: the source is free form and `+ 41` in column 73 counts
    implicit none
    integer :: i
    i = 1                                                               + 41
    if (i /= 42) error stop
    print *, i
end program
