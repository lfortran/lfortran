module namelist_58_physics
    implicit none
    integer :: number_of_species = 0
end module

module namelist_58_mod
    implicit none

    type :: item_t
        integer :: id = 0
        real(8) :: val = 0.0d0
    end type

contains

    ! Truchas pattern: automatic real(8) and character arrays sized by a
    ! renamed module variable (including zero-size when number_of_species == 0).
    subroutine test_module_bound()
        use namelist_58_physics, only: nspecies => number_of_species
        implicit none
        integer :: tag
        real(8) :: inflow_conc(nspecies)
        character(len=16) :: inflow_conc_func(nspecies)
        namelist /flow_bc/ tag, inflow_conc, inflow_conc_func
        character(len=200) :: buf
        character(len=200) :: lines(10)
        integer :: ios

        tag = 0
        inflow_conc = 0.0d0
        inflow_conc_func = ''

        if (nspecies == 0) then
            buf = '&flow_bc tag = 7 /'
            read(buf, nml=flow_bc, iostat=ios)
            if (ios /= 0 .or. tag /= 7) error stop 1

            ! Round-trip WRITE -> READ with zero-size automatic arrays
            lines = ''
            write(lines, nml=flow_bc, iostat=ios)
            if (ios /= 0) error stop 2
            tag = 0
            read(lines, nml=flow_bc, iostat=ios)
            if (ios /= 0 .or. tag /= 7) error stop 3
        else
            buf = '&flow_bc tag = 11, inflow_conc = 1.25d0, 2.5d0, ' // &
                  'inflow_conc_func = "alpha", "beta" /'
            read(buf, nml=flow_bc, iostat=ios)
            if (ios /= 0 .or. tag /= 11) error stop 4
            if (abs(inflow_conc(1) - 1.25d0) > 1.0d-12) error stop 5
            if (abs(inflow_conc(2) - 2.5d0) > 1.0d-12) error stop 6
            if (trim(inflow_conc_func(1)) /= 'alpha') error stop 7
            if (trim(inflow_conc_func(2)) /= 'beta') error stop 8

            ! Indexed partial read
            buf = '&flow_bc inflow_conc(2) = 9.5d0, inflow_conc_func(1) = "gamma" /'
            read(buf, nml=flow_bc, iostat=ios)
            if (ios /= 0) error stop 9
            if (abs(inflow_conc(1) - 1.25d0) > 1.0d-12) error stop 10
            if (abs(inflow_conc(2) - 9.5d0) > 1.0d-12) error stop 11
            if (trim(inflow_conc_func(1)) /= 'gamma') error stop 12
            if (trim(inflow_conc_func(2)) /= 'beta') error stop 13

            ! Round-trip WRITE -> READ
            lines = ''
            write(lines, nml=flow_bc, delim='quote', iostat=ios)
            if (ios /= 0) error stop 14
            tag = 0
            inflow_conc = 0.0d0
            inflow_conc_func = ''
            read(lines, nml=flow_bc, iostat=ios)
            if (ios /= 0 .or. tag /= 11) error stop 15
            if (abs(inflow_conc(1) - 1.25d0) > 1.0d-12) error stop 16
            if (abs(inflow_conc(2) - 9.5d0) > 1.0d-12) error stop 17
            if (trim(inflow_conc_func(1)) /= 'gamma') error stop 18
            if (trim(inflow_conc_func(2)) /= 'beta') error stop 19
        end if
    end subroutine

    ! 1D automatic arrays of multiple intrinsic types + non-constant character len
    subroutine test_1d_types(n, clen)
        implicit none
        integer, intent(in) :: n, clen
        integer :: iv(n)
        real(4) :: r4v(n)
        real(8) :: r8v(n)
        logical :: lv(n)
        character(len=clen) :: cv(n)
        namelist /g1d/ iv, r4v, r8v, lv, cv
        character(len=256) :: buf
        character(len=200) :: lines(16)
        integer :: ios

        iv = 0
        r4v = 0.0
        r8v = 0.0d0
        lv = .false.
        cv = ''

        buf = '&g1d iv = 10, 20, 30, r4v = 1.5, 2.5, 3.5, ' // &
              'r8v = -1.25d0, 0.0d0, 4.75d0, lv = T, F, T, ' // &
              'cv = "one", "two", "three" /'
        read(buf, nml=g1d, iostat=ios)
        if (ios /= 0) error stop 20
        if (iv(1) /= 10 .or. iv(2) /= 20 .or. iv(3) /= 30) error stop 21
        if (abs(r4v(1) - 1.5) > 1.0e-6 .or. abs(r4v(2) - 2.5) > 1.0e-6 .or. &
            abs(r4v(3) - 3.5) > 1.0e-6) error stop 22
        if (abs(r8v(1) + 1.25d0) > 1.0d-12 .or. abs(r8v(2)) > 1.0d-12 .or. &
            abs(r8v(3) - 4.75d0) > 1.0d-12) error stop 23
        if (.not. lv(1) .or. lv(2) .or. .not. lv(3)) error stop 24
        if (trim(cv(1)) /= 'one' .or. trim(cv(2)) /= 'two' .or. &
            trim(cv(3)) /= 'three') error stop 25

        ! Partial indexed read
        buf = '&g1d iv(2) = 200, r4v(3) = 9.5, lv(2) = T, cv(2) = "TWO!" /'
        read(buf, nml=g1d, iostat=ios)
        if (ios /= 0) error stop 26
        if (iv(1) /= 10 .or. iv(2) /= 200 .or. iv(3) /= 30) error stop 27
        if (abs(r4v(3) - 9.5) > 1.0e-6) error stop 28
        if (.not. lv(2)) error stop 29
        if (trim(cv(2)) /= 'TWO!') error stop 30

        ! WRITE -> READ round-trip
        lines = ''
        write(lines, nml=g1d, delim='quote', iostat=ios)
        if (ios /= 0) error stop 31
        iv = 0; r4v = 0.0; r8v = 0.0d0; lv = .false.; cv = ''
        read(lines, nml=g1d, iostat=ios)
        if (ios /= 0) error stop 32
        if (iv(1) /= 10 .or. iv(2) /= 200 .or. iv(3) /= 30) error stop 33
        if (abs(r4v(1) - 1.5) > 1.0e-6 .or. abs(r4v(3) - 9.5) > 1.0e-6) error stop 34
        if (abs(r8v(1) + 1.25d0) > 1.0d-12 .or. abs(r8v(3) - 4.75d0) > 1.0d-12) error stop 35
        if (.not. lv(1) .or. .not. lv(2) .or. .not. lv(3)) error stop 36
        if (trim(cv(1)) /= 'one' .or. trim(cv(2)) /= 'TWO!' .or. &
            trim(cv(3)) /= 'three') error stop 37
    end subroutine

    ! 2D automatic arrays (numeric and character)
    subroutine test_2d(m, n)
        implicit none
        integer, intent(in) :: m, n
        integer :: mat(m, n)
        real(8) :: grid(m, n)
        character(len=8) :: words(m, n)
        namelist /g2d/ mat, grid, words
        character(len=256) :: buf
        character(len=200) :: lines(16)
        integer :: ios

        mat = 0
        grid = 0.0d0
        words = ''

        buf = '&g2d mat = 1, 2, 3, 4, 5, 6, ' // &
              'grid = 1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0, ' // &
              'words = "a1", "a2", "b1", "b2", "c1", "c2" /'
        read(buf, nml=g2d, iostat=ios)
        if (ios /= 0) error stop 40
        ! Column-major order for (2, 3): (1,1)=1, (2,1)=2, (1,2)=3, (2,2)=4, (1,3)=5, (2,3)=6
        if (mat(1, 1) /= 1 .or. mat(2, 1) /= 2 .or. mat(1, 2) /= 3 .or. &
            mat(2, 2) /= 4 .or. mat(1, 3) /= 5 .or. mat(2, 3) /= 6) error stop 41
        if (abs(grid(2, 3) - 6.0d0) > 1.0d-12) error stop 42
        if (trim(words(1, 1)) /= 'a1' .or. trim(words(2, 1)) /= 'a2' .or. &
            trim(words(1, 2)) /= 'b1' .or. trim(words(2, 3)) /= 'c2') error stop 43

        ! Indexed 2D read and section read
        buf = '&g2d mat(2, 1) = 22, grid(:, 2) = 30.5d0, 40.5d0, words(1, 3) = "Z1" /'
        read(buf, nml=g2d, iostat=ios)
        if (ios /= 0) error stop 44
        if (mat(2, 1) /= 22 .or. mat(1, 1) /= 1) error stop 45
        if (abs(grid(1, 2) - 30.5d0) > 1.0d-12 .or. &
            abs(grid(2, 2) - 40.5d0) > 1.0d-12) error stop 46
        if (trim(words(1, 3)) /= 'Z1') error stop 47

        ! WRITE -> READ round-trip
        lines = ''
        write(lines, nml=g2d, delim='quote', iostat=ios)
        if (ios /= 0) error stop 48
        mat = 0; grid = 0.0d0; words = ''
        read(lines, nml=g2d, iostat=ios)
        if (ios /= 0) error stop 49
        if (mat(2, 1) /= 22 .or. mat(2, 3) /= 6) error stop 50
        if (abs(grid(1, 2) - 30.5d0) > 1.0d-12 .or. &
            abs(grid(2, 2) - 40.5d0) > 1.0d-12) error stop 51
        if (trim(words(1, 3)) /= 'Z1' .or. trim(words(2, 3)) /= 'c2') error stop 52
    end subroutine

    ! Non-default lower bounds: 0:n, lo:hi, 2D lo:hi, fixed-size & allocatable
    subroutine test_lower_bounds(n, lo, hi)
        implicit none
        integer, intent(in) :: n, lo, hi
        real :: a(0:n)
        integer :: b(lo:hi)
        real(8) :: c(0:1, lo:hi)
        integer :: fix_lb(-1:1)
        integer, allocatable :: alloc_lb(:)
        namelist /glb/ a, b, c, fix_lb, alloc_lb
        character(len=256) :: buf
        character(len=200) :: lines(16)
        integer :: ios

        allocate(alloc_lb(-2:0))
        a = 0.0
        b = 0
        c = 0.0d0
        fix_lb = 0
        alloc_lb = 0

        ! Full array read
        buf = '&glb a = 1.0, 2.0, 3.0, b = 10, 20, 30, ' // &
              'c = 1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0, ' // &
              'fix_lb = 7, 8, 9, alloc_lb = 11, 12, 13 /'
        read(buf, nml=glb, iostat=ios)
        if (ios /= 0) error stop 60
        if (abs(a(0) - 1.0) > 1.0e-6 .or. abs(a(1) - 2.0) > 1.0e-6 .or. &
            abs(a(2) - 3.0) > 1.0e-6) error stop 61
        if (b(-1) /= 10 .or. b(0) /= 20 .or. b(1) /= 30) error stop 62
        if (abs(c(0, -1) - 1.0d0) > 1.0d-12 .or. abs(c(1, -1) - 2.0d0) > 1.0d-12 .or. &
            abs(c(0, 1) - 5.0d0) > 1.0d-12 .or. abs(c(1, 1) - 6.0d0) > 1.0d-12) error stop 63
        if (fix_lb(-1) /= 7 .or. fix_lb(0) /= 8 .or. fix_lb(1) /= 9) error stop 64
        if (alloc_lb(-2) /= 11 .or. alloc_lb(-1) /= 12 .or. alloc_lb(0) /= 13) error stop 65

        ! Indexed reads using non-default lower bounds
        buf = '&glb a(0) = 9.5, b(-1) = 100, b(0:1) = 200, 300, ' // &
              'c(0, 0) = 33.5d0, c(1, 1) = 66.5d0, ' // &
              'fix_lb(-1) = 77, alloc_lb(-2) = 111 /'
        read(buf, nml=glb, iostat=ios)
        if (ios /= 0) error stop 66
        if (abs(a(0) - 9.5) > 1.0e-6 .or. abs(a(1) - 2.0) > 1.0e-6) error stop 67
        if (b(-1) /= 100 .or. b(0) /= 200 .or. b(1) /= 300) error stop 68
        if (abs(c(0, 0) - 33.5d0) > 1.0d-12 .or. abs(c(1, 1) - 66.5d0) > 1.0d-12) error stop 69
        if (fix_lb(-1) /= 77 .or. fix_lb(0) /= 8) error stop 70
        if (alloc_lb(-2) /= 111 .or. alloc_lb(0) /= 13) error stop 71

        ! Out-of-bounds index below lower bound must fail with iostat /= 0
        buf = '&glb a(-1) = 1.0 /'
        read(buf, nml=glb, iostat=ios)
        if (ios == 0) error stop 72

        ! WRITE -> READ round-trip
        lines = ''
        write(lines, nml=glb, iostat=ios)
        if (ios /= 0) error stop 73
        a = 0.0; b = 0; c = 0.0d0; fix_lb = 0; alloc_lb = 0
        read(lines, nml=glb, iostat=ios)
        if (ios /= 0) error stop 74
        if (abs(a(0) - 9.5) > 1.0e-6 .or. abs(a(2) - 3.0) > 1.0e-6) error stop 75
        if (b(-1) /= 100 .or. b(0) /= 200 .or. b(1) /= 300) error stop 76
        if (abs(c(0, 0) - 33.5d0) > 1.0d-12 .or. abs(c(1, 1) - 66.5d0) > 1.0d-12) error stop 77
        if (fix_lb(-1) /= 77 .or. alloc_lb(-2) /= 111) error stop 78
    end subroutine

    ! Automatic array of derived types (including non-default lower bound)
    subroutine test_derived_auto(n)
        implicit none
        integer, intent(in) :: n
        type(item_t) :: pts(n)
        type(item_t) :: pts_lb(0:n-1)
        namelist /gdt/ pts, pts_lb
        character(len=256) :: buf
        character(len=200) :: lines(16)
        integer :: ios

        pts%id = 0; pts%val = 0.0d0
        pts_lb%id = 0; pts_lb%val = 0.0d0

        buf = '&gdt pts(1)%id = 5, pts(1)%val = 1.5d0, ' // &
              'pts(2)%id = 6, pts(2)%val = 2.5d0, ' // &
              'pts_lb(0)%id = 8, pts_lb(0)%val = 3.5d0, ' // &
              'pts_lb(1)%id = 9, pts_lb(1)%val = 4.5d0 /'
        read(buf, nml=gdt, iostat=ios)
        if (ios /= 0) error stop 80
        if (pts(1)%id /= 5 .or. abs(pts(1)%val - 1.5d0) > 1.0d-12) error stop 81
        if (pts(2)%id /= 6 .or. abs(pts(2)%val - 2.5d0) > 1.0d-12) error stop 82
        if (pts_lb(0)%id /= 8 .or. abs(pts_lb(0)%val - 3.5d0) > 1.0d-12) error stop 83
        if (pts_lb(1)%id /= 9 .or. abs(pts_lb(1)%val - 4.5d0) > 1.0d-12) error stop 84

        lines = ''
        write(lines, nml=gdt, iostat=ios)
        if (ios /= 0) error stop 85
        pts%id = 0; pts%val = 0.0d0
        pts_lb%id = 0; pts_lb%val = 0.0d0
        read(lines, nml=gdt, iostat=ios)
        if (ios /= 0) error stop 86
        if (pts(1)%id /= 5 .or. abs(pts(2)%val - 2.5d0) > 1.0d-12) error stop 87
        if (pts_lb(0)%id /= 8 .or. abs(pts_lb(1)%val - 4.5d0) > 1.0d-12) error stop 88
    end subroutine

end module

program namelist_58
    use namelist_58_physics
    use namelist_58_mod
    implicit none

    number_of_species = 0
    call test_module_bound()

    number_of_species = 2
    call test_module_bound()

    call test_1d_types(3, 12)
    call test_2d(2, 3)
    call test_lower_bounds(2, -1, 1)
    call test_derived_auto(2)

    print *, "ok"
end program
