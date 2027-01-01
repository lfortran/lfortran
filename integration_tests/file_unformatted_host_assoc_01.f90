module file_unformatted_host_assoc_01_mod
    implicit none
contains
    subroutine test_host_assoc_scalars(opt_ikpt)
        integer, intent(in), optional :: opt_ikpt
        integer :: u
        integer :: ikpt, val_i
        integer, target :: ti4
        integer(8), target :: ti8
        real, target :: tr4
        real(8), target :: tr8
        complex, target :: tc4
        complex(8), target :: tc8
        logical, target :: tl
        character(len=5), target :: ts

        integer, pointer :: pi4
        integer(8), pointer :: pi8
        real, pointer :: pr4
        real(8), pointer :: pr8
        complex, pointer :: pc4
        complex(8), pointer :: pc8
        logical, pointer :: pl
        character(len=5), pointer :: ps

        integer, allocatable :: ai4
        real(8), allocatable :: ar8
        complex(8), allocatable :: ac8
        logical, allocatable :: al
        character(len=:), allocatable :: as

        integer :: vi4, vai4, vopt
        integer(8) :: vi8
        real :: vr4
        real(8) :: vr8, var8
        complex :: vc4
        complex(8) :: vc8, vac8
        logical :: vl, val
        character(len=5) :: vs, vas

        ikpt = 7
        ti4 = 42; pi4 => ti4
        ti8 = 1234567890123_8; pi8 => ti8
        tr4 = 1.5; pr4 => tr4
        tr8 = 2.25d0; pr8 => tr8
        tc4 = (1.0, -2.0); pc4 => tc4
        tc8 = (3.5d0, -4.5d0); pc8 => tc8
        tl = .true.; pl => tl
        ts = "hello"; ps => ts

        ai4 = 99
        ar8 = 7.5d0
        ac8 = (-1.0d0, 2.0d0)
        al = .true.
        as = "world"

        open(newunit=u, status='scratch', form='unformatted')
        call inner_write()
        rewind(u)
        read(u) val_i, vopt
        read(u) vi4, vi8, vr4, vr8, vc4, vc8, vl, vs
        read(u) vai4, var8, vac8, val, vas
        rewind(u)
        ikpt = 0
        ti4 = 0; ti8 = 0; tr4 = 0.0; tr8 = 0.0d0
        tc4 = (0.0, 0.0); tc8 = (0.0d0, 0.0d0); tl = .false.; ts = "     "
        ai4 = 0; ar8 = 0.0d0; ac8 = (0.0d0, 0.0d0); al = .false.; as = "     "
        call inner_read()
        close(u)

        if (val_i /= 7 .or. ikpt /= 7) error stop 1
        if (vopt /= 123) error stop 2
        if (vi4 /= 42 .or. pi4 /= 42) error stop 3
        if (vi8 /= 1234567890123_8 .or. pi8 /= 1234567890123_8) error stop 4
        if (abs(vr4 - 1.5) > 1.0e-6 .or. abs(pr4 - 1.5) > 1.0e-6) error stop 5
        if (abs(vr8 - 2.25d0) > 1.0d-12 .or. abs(pr8 - 2.25d0) > 1.0d-12) error stop 6
        if (abs(vc4 - (1.0, -2.0)) > 1.0e-6 .or. abs(pc4 - (1.0, -2.0)) > 1.0e-6) error stop 7
        if (abs(vc8 - (3.5d0, -4.5d0)) > 1.0d-12 .or. abs(pc8 - (3.5d0, -4.5d0)) > 1.0d-12) error stop 8
        if (.not. vl .or. .not. pl) error stop 9
        if (vs /= "hello" .or. ps /= "hello") error stop 10
        if (vai4 /= 99 .or. ai4 /= 99) error stop 11
        if (abs(var8 - 7.5d0) > 1.0d-12 .or. abs(ar8 - 7.5d0) > 1.0d-12) error stop 12
        if (abs(vac8 - (-1.0d0, 2.0d0)) > 1.0d-12 .or. abs(ac8 - (-1.0d0, 2.0d0)) > 1.0d-12) error stop 13
        if (.not. val .or. .not. al) error stop 14
        if (vas /= "world" .or. as /= "world") error stop 15
    contains
        subroutine inner_write()
            write(u) ikpt, opt_ikpt
            write(u) pi4, pi8, pr4, pr8, pc4, pc8, pl, ps
            write(u) ai4, ar8, ac8, al, as
        end subroutine inner_write

        subroutine inner_read()
            integer :: tmp_opt
            read(u) ikpt, tmp_opt
            if (tmp_opt /= 123) error stop 16
            read(u) pi4, pi8, pr4, pr8, pc4, pc8, pl, ps
            read(u) ai4, ar8, ac8, al, as
        end subroutine inner_read
    end subroutine test_host_assoc_scalars
end module file_unformatted_host_assoc_01_mod

program file_unformatted_host_assoc_01
    use file_unformatted_host_assoc_01_mod
    implicit none
    call test_host_assoc_scalars(123)
end program file_unformatted_host_assoc_01
