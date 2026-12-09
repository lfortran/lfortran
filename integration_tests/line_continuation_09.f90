program line_continuation_09
    ! Free-form continuation without a leading `&` resumes at character
    ! position 1 of the continuation line (F2018 6.3.2.4), keeping leading
    ! blanks so adjacent tokens remain separated.
    implicit none
    integer&
        :: ik, ibnd, cnt, i
    real&
        x
    inte&
        &ger :: z

    x = 1.5
    i = 2
    z = 0
    if (i == 2) call&
        add_to(z, i)

    cnt = 0
    KPOINTS_LOOP: DO ik = 1, 2
        IF_GAMMA_ONLY: IF (.true.) THEN
            IBND_LOOP_K: DO ibnd = 1, 2
                cnt = cnt + 1
            ENDDO&
            IBND_LOOP_K
        ENDIF& ! trailing comment
        ! intervening comment line

        IF_GAMMA_ONLY
    ENDDO&
    KPOINTS_LOOP

    SINGLE_SPACE: do ik = 1, 3
        cnt = cnt + 1
    end do&
 SINGLE_SPACE

    if (abs(x - 1.5) > 1.0e-6) error stop 1
    if (z /= 2) error stop 2
    if (cnt /= 7) error stop 3
    print *, x, z, cnt

contains

    subroutine add_to(a, b)
        integer, intent(inout) :: a
        integer, intent(in) :: b
        a = a + b
    end subroutine add_to

end program line_continuation_09
