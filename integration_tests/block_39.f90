! Automatic arrays inside BLOCK constructs whose bounds reference a
! use-associated module variable, in internal subroutines (of a program
! and of a module procedure), module procedures, external procedures,
! nested BLOCKs, multiple consecutive BLOCKs, and directly in a program.
module block_39_comm
    use iso_fortran_env, only: int32, int64, real32, real64
    implicit none
    integer :: npe = 4
end module block_39_comm

module block_39_mod
    use block_39_comm
    implicit none
contains

    subroutine mod_sub(expected_sum)
        integer, intent(in) :: expected_sum
        integer :: host_n
        host_n = 3

        block
            integer(int32) :: a(npe)
            a = 5_int32
            if (size(a) /= npe) error stop 1
            if (sum(a) /= 5 * npe) error stop 2
        end block

        call mod_internal()
    contains
        subroutine mod_internal()
            block
                integer :: b(npe), c(host_n)
                b = 2
                c = 4
                if (size(b) /= npe) error stop 3
                if (size(c) /= host_n) error stop 4
                if (sum(b) + sum(c) /= expected_sum) error stop 5
            end block
            block
                block
                    integer :: d(npe + 1)
                    d = 3
                    if (size(d) /= npe + 1) error stop 6
                    if (sum(d) /= 3 * (npe + 1)) error stop 7
                end block
            end block
        end subroutine mod_internal
    end subroutine mod_sub

end module block_39_mod

subroutine block_39_ext_sub()
    use block_39_comm
    implicit none
    block
        integer :: e(npe)
        e = 9
        if (size(e) /= npe) error stop 8
        if (sum(e) /= 9 * npe) error stop 9
    end block
end subroutine block_39_ext_sub

subroutine block_39_use_in_block()
    implicit none
    block
        use block_39_comm
        integer :: f(npe)
        f = 4
        if (size(f) /= npe) error stop 12
        if (sum(f) /= 4 * npe) error stop 13
    end block
end subroutine block_39_use_in_block

program block_39
    use block_39_comm
    use block_39_mod
    implicit none
    integer :: host_size

    interface
        subroutine block_39_ext_sub()
        end subroutine block_39_ext_sub
        subroutine block_39_use_in_block()
        end subroutine block_39_use_in_block
    end interface

    host_size = 5

    ! BLOCK directly in main program
    block
        integer :: p_arr(npe)
        p_arr = 11
        if (size(p_arr) /= npe) error stop 10
        if (sum(p_arr) /= 11 * npe) error stop 11
    end block

    call scat_scalar()
    call nested_blocks()
    call host_and_mod_var()
    call mod_sub(2 * npe + 4 * 3)
    call block_39_ext_sub()
    call block_39_use_in_block()

    ! Verify dynamic change of module variable is observed
    npe = 6
    call scat_scalar()
    call nested_blocks()
    call mod_sub(2 * npe + 4 * 3)
    call block_39_ext_sub()
    call block_39_use_in_block()

    print *, "ok"
contains

    subroutine scat_scalar()
        block
            integer(int32) :: src(npe)
            src = 7_int32
            if (size(src) /= npe) error stop 20
            if (sum(src) /= 7 * npe) error stop 21
        end block
        block
            integer(int64) :: src(npe)
            src = 8_int64
            if (size(src) /= npe) error stop 22
            if (sum(src) /= 8_int64 * npe) error stop 23
        end block
        block
            real(real32) :: src(npe)
            src = 2.0_real32
            if (size(src) /= npe) error stop 24
            if (abs(sum(src) - 2.0_real32 * npe) > 1.0e-5_real32) error stop 25
        end block
        block
            real(real64) :: src(npe)
            src = 3.0_real64
            if (size(src) /= npe) error stop 26
            if (abs(sum(src) - 3.0_real64 * npe) > 1.0e-12_real64) error stop 27
        end block
    end subroutine scat_scalar

    subroutine nested_blocks()
        block
            integer :: outer_arr(npe)
            outer_arr = 1
            block
                integer :: inner_arr(npe + 2)
                inner_arr = 2
                if (size(outer_arr) /= npe) error stop 30
                if (size(inner_arr) /= npe + 2) error stop 31
                if (sum(outer_arr) + sum(inner_arr) /= npe + 2 * (npe + 2)) error stop 32
            end block
        end block
    end subroutine nested_blocks

    subroutine host_and_mod_var()
        associate (k => host_size)
            block
                integer :: m_arr(npe), h_arr(host_size), a_arr(k)
                m_arr = 1
                h_arr = 2
                a_arr = 3
                if (size(m_arr) /= npe) error stop 40
                if (size(h_arr) /= host_size) error stop 41
                if (size(a_arr) /= host_size) error stop 42
                if (sum(m_arr) /= npe) error stop 43
                if (sum(h_arr) /= 2 * host_size) error stop 44
                if (sum(a_arr) /= 3 * host_size) error stop 45
            end block
        end associate
    end subroutine host_and_mod_var

end program block_39
