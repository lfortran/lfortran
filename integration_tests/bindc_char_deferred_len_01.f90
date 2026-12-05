! A deferred-length allocatable or pointer character scalar dummy of a
! bind(c) procedure is a rank-0 C descriptor (F2018 18.3.6) whose base_addr
! and elem_len the callee may change. The callee reads it like any other
! string, also in output statements. An optional one is present if its C
! descriptor is, even if it is unallocated or disassociated (F2018 15.5.2.12).
module bindc_char_deferred_len_01_m
    use iso_c_binding, only: c_bool, c_char, c_int
    implicit none
    character(kind=c_char, len=6), target :: qrstuv = 'qrstuv'

    interface
        integer(c_int) function bcdl01_c_ptr_in(s) bind(c)
            import :: c_char, c_int
            character(kind=c_char, len=:), pointer, intent(in) :: s
        end function
        subroutine bcdl01_c_ptr_set(s, nullify) bind(c)
            import :: c_char, c_int
            character(kind=c_char, len=:), pointer, intent(inout) :: s
            integer(c_int), value :: nullify
        end subroutine
        integer(c_int) function bcdl01_c_alloc_in(s) bind(c)
            import :: c_char, c_int
            character(kind=c_char, len=:), allocatable, intent(in) :: s
        end function
        subroutine bcdl01_c_alloc_set(s) bind(c)
            import :: c_char
            character(kind=c_char, len=:), allocatable, intent(inout) :: s
        end subroutine
        integer(c_int) function bcdl01_c_drive() bind(c)
            import :: c_int
        end function
        integer(c_int) function bcdl01_c_drive_opt() bind(c)
            import :: c_int
        end function
    end interface

contains

    ! Called from C with an associated and a disassociated pointer.
    integer(c_int) function bcdl01_f_ptr(s) bind(c)
        character(kind=c_char, len=:), pointer :: s
        character(len=8) :: buf
        if (associated(s)) then
            bcdl01_f_ptr = len(s)
            if (s /= 'abcd') bcdl01_f_ptr = 0
            write(buf, '(a)') s
            if (buf /= 'abcd') bcdl01_f_ptr = 0
            print *, s
        else
            bcdl01_f_ptr = -1
        end if
        s => qrstuv
    end function

    ! Called from C with an allocated allocatable.
    subroutine bcdl01_f_alloc(s) bind(c)
        character(kind=c_char, len=:), allocatable :: s
        character(len=8) :: buf
        if (.not. allocated(s)) error stop 101
        if (len(s) /= 3) error stop 102
        if (s /= 'abc') error stop 103
        write(buf, '(a)') s
        if (buf /= 'abc') error stop 104
        print *, s
        s = 'a longer string'
    end subroutine

    integer(c_int) function ff_ptr_in(s) bind(c)
        character(kind=c_char, len=:), pointer, intent(in) :: s
        character(len=20) :: buf
        if (associated(s)) then
            ff_ptr_in = len(s)
            write(buf, '(a)') s
            if (buf /= 'abcdefghijklmnop') ff_ptr_in = 0
            print *, s
        else
            ff_ptr_in = -1
        end if
    end function

    subroutine ff_ptr(s, nullify) bind(c)
        character(kind=c_char, len=:), pointer, intent(inout) :: s
        logical(c_bool), value :: nullify
        character(len=8) :: buf
        if (.not. associated(s)) error stop 111
        if (len(s) /= 4) error stop 112
        if (s /= 'abcd') error stop 113
        write(buf, '(a)') s
        if (buf /= 'abcd') error stop 114
        write(buf, '(a,a)') s, '!'
        if (buf /= 'abcd!') error stop 115
        print *, s
        s(1:1) = 'A'
        if (nullify) then
            nullify(s)
        else
            s => qrstuv
        end if
    end subroutine

    subroutine ff_alloc(s, dealloc) bind(c)
        character(kind=c_char, len=:), allocatable, intent(inout) :: s
        logical(c_bool), value :: dealloc
        character(len=8) :: buf
        if (.not. allocated(s)) error stop 121
        if (len(s) /= 5) error stop 122
        if (s /= 'Hello') error stop 123
        write(buf, '(a)') s
        if (buf /= 'Hello') error stop 124
        write(buf, '(a,a)') s, '!'
        if (buf /= 'Hello!') error stop 125
        print *, s
        if (dealloc) then
            deallocate(s)
        else
            s = s // ', World'
        end if
    end subroutine

    ! 0 if absent, 2 if allocated, else 1 after allocating it.
    integer(c_int) function bcdl01_f_opt_alloc(s) bind(c)
        character(kind=c_char, len=:), allocatable, optional, intent(inout) :: s
        if (.not. present(s)) then
            bcdl01_f_opt_alloc = 0
        else if (allocated(s)) then
            bcdl01_f_opt_alloc = 2
        else
            bcdl01_f_opt_alloc = 1
            s = 'made'
        end if
    end function

    ! 0 if absent, 2 if associated, else 1 after associating it.
    integer(c_int) function bcdl01_f_opt_ptr(s) bind(c)
        character(kind=c_char, len=:), pointer, optional, intent(inout) :: s
        if (.not. present(s)) then
            bcdl01_f_opt_ptr = 0
        else if (associated(s)) then
            bcdl01_f_opt_ptr = 2
        else
            bcdl01_f_opt_ptr = 1
            s => qrstuv
        end if
    end function

    ! Forwards its optional dummies.
    integer(c_int) function ff_opt_fwd(s, p) bind(c)
        character(kind=c_char, len=:), allocatable, optional, intent(inout) :: s
        character(kind=c_char, len=:), pointer, optional, intent(inout) :: p
        ff_opt_fwd = 10 * bcdl01_f_opt_alloc(s) + bcdl01_f_opt_ptr(p)
    end function

    subroutine ff_alloc_out(s) bind(c)
        character(kind=c_char, len=:), allocatable, intent(out) :: s
        if (allocated(s)) error stop 131
        allocate(character(len=3) :: s)
        s = 'new'
    end subroutine

end module

program bindc_char_deferred_len_01
    use iso_c_binding, only: c_char, c_int, c_bool
    use bindc_char_deferred_len_01_m
    implicit none
    character(kind=c_char, len=16), target :: t = 'abcdefghijklmnop'
    character(kind=c_char, len=4), target :: u
    character(kind=c_char, len=:), pointer :: x
    character(kind=c_char, len=:), allocatable :: a

    ! Fortran -> C: pointer
    x => t
    if (bcdl01_c_ptr_in(x) /= 16) error stop 1
    nullify(x)
    if (bcdl01_c_ptr_in(x) /= -1) error stop 2
    u = 'abcd'
    x => u
    call bcdl01_c_ptr_set(x, 0_c_int)
    if (.not. associated(x)) error stop 3
    if (len(x) /= 3) error stop 4
    if (x /= 'xyz') error stop 5
    x => u
    call bcdl01_c_ptr_set(x, 1_c_int)
    if (associated(x)) error stop 6

    ! Fortran -> C: allocatable
    if (bcdl01_c_alloc_in(a) /= -1) error stop 7
    a = 'Hello'
    if (bcdl01_c_alloc_in(a) /= 5) error stop 8
    deallocate(a)
    call bcdl01_c_alloc_set(a)
    if (.not. allocated(a)) error stop 9
    if (len(a) /= 2) error stop 10
    if (a /= 'ok') error stop 11
    deallocate(a)

    ! C -> Fortran
    if (bcdl01_c_drive() /= 0) error stop 20

    ! Fortran -> Fortran bind(c)
    x => t
    if (ff_ptr_in(x) /= 16) error stop 30
    nullify(x)
    if (ff_ptr_in(x) /= -1) error stop 31
    u = 'abcd'
    x => u
    call ff_ptr(x, .false._c_bool)
    if (u /= 'Abcd') error stop 32
    if (.not. associated(x, qrstuv)) error stop 33
    if (len(x) /= 6) error stop 34
    u = 'abcd'
    x => u
    call ff_ptr(x, .true._c_bool)
    if (associated(x)) error stop 35
    a = 'Hello'
    call ff_alloc(a, .false._c_bool)
    if (len(a) /= 12) error stop 40
    if (a /= 'Hello, World') error stop 41
    a = 'Hello'
    call ff_alloc(a, .true._c_bool)
    if (allocated(a)) error stop 42
    a = 'old value'
    call ff_alloc_out(a)
    if (len(a) /= 3) error stop 43
    if (a /= 'new') error stop 44

    ! Optional dummies: absent, and present even if unallocated or
    ! disassociated. GFortran 15 takes the latter for absent.
    if (bcdl01_f_opt_alloc() /= 0) error stop 50
    if (bcdl01_f_opt_ptr() /= 0) error stop 51
    if (ff_opt_fwd() /= 0) error stop 52
    if (bcdl01_f_opt_alloc(a) /= 2) error stop 53
    x => u
    if (bcdl01_f_opt_ptr(x) /= 2) error stop 54
    if (ff_opt_fwd(a, x) /= 22) error stop 55
#ifndef __GFORTRAN__
    deallocate(a)
    if (bcdl01_f_opt_alloc(a) /= 1) error stop 56
    if (.not. allocated(a)) error stop 57
    if (a /= 'made') error stop 58
    nullify(x)
    if (bcdl01_f_opt_ptr(x) /= 1) error stop 59
    if (.not. associated(x, qrstuv)) error stop 60
    deallocate(a)
    nullify(x)
    if (ff_opt_fwd(a, x) /= 11) error stop 61
    if (.not. allocated(a)) error stop 62
    if (a /= 'made') error stop 63
    if (.not. associated(x, qrstuv)) error stop 64
    if (bcdl01_c_drive_opt() /= 0) error stop 65
#endif
    print *, 'ok'
end program
