program file_unformatted_derived_type_array_01
    implicit none

    type :: simple_t
        integer :: a
    end type simple_t

    type :: inner_t
        integer :: id
        real(8) :: val
    end type inner_t

    type :: mixed_t
        integer :: a
        real(8) :: b
        logical :: flag
        character(len=4) :: tag
        integer :: vals(3)
        type(inner_t) :: sub
    end type mixed_t

    type :: run_t
        integer :: a
        real(8) :: b
    end type run_t

    type :: marker_t
        type(run_t), allocatable :: runs(:, :)
    end type marker_t

    type :: arr_only_t
        integer :: v(3)
    end type arr_only_t

    type :: two_str_t
        character(len=2) :: a
        character(len=5) :: b
    end type two_str_t

    type(simple_t) :: s_in(3), s_out(3)
    type(mixed_t) :: m_in(2), m_out(2), m_s1, m_s2
    type(run_t) :: w(4), r(4)
    type(run_t), allocatable :: dyn_in(:), dyn_out(:)
    type(marker_t) :: mk_in, mk_out
    type(arr_only_t), allocatable :: ao_in(:), ao_out(:)
    type(two_str_t), allocatable :: ts_in(:), ts_out(:), ts2_in(:, :), ts2_out(:, :)
    type(run_t) :: grid_in(2, 3), grid_out(2, 3), flat_out(6), sub_out(2, 2)
    type(run_t) :: lb_in(0:2), lb_out(0:2)
    type(run_t), allocatable :: dyn_lb_in(:), dyn_lb_out(:)
    type(run_t), allocatable :: empty_in(:), empty_out(:)
    type(run_t) :: fmt_out(3), fmt_sec(4)
    character(len=80) :: buf
    integer :: u, ios, i, j, k, n, m, i_set

    ! 1. Whole simple derived-type array
    s_in(1)%a = 11
    s_in(2)%a = 22
    s_in(3)%a = 33
    s_out%a = 0
    open(newunit=u, form="unformatted", status="scratch")
    write(u) s_in
    rewind(u)
    read(u) s_out
    close(u)
    if (s_out(1)%a /= 11 .or. s_out(2)%a /= 22 .or. s_out(3)%a /= 33) error stop 1

    ! 2. Whole mixed derived-type array (integer, real(8), logical, character,
    !    fixed-size array component, nested derived type) + scalar compatibility
    m_in(1) = mixed_t(10, 1.5d0, .true., "abcd", [1, 2, 3], inner_t(100, -2.5d0))
    m_in(2) = mixed_t(20, 2.5d0, .false., "xyzw", [4, 5, 6], inner_t(200, 3.25d0))
    open(newunit=u, form="unformatted", status="scratch")
    write(u) m_in
    rewind(u)
    read(u) m_out
    rewind(u)
    read(u) m_s1, m_s2
    close(u)
    do i = 1, 2
        if (m_out(i)%a /= m_in(i)%a) error stop 2
        if (abs(m_out(i)%b - m_in(i)%b) > 1.0d-12) error stop 3
        if (m_out(i)%flag .neqv. m_in(i)%flag) error stop 4
        if (m_out(i)%tag /= m_in(i)%tag) error stop 5
        if (any(m_out(i)%vals /= m_in(i)%vals)) error stop 6
        if (m_out(i)%sub%id /= m_in(i)%sub%id) error stop 7
        if (abs(m_out(i)%sub%val - m_in(i)%sub%val) > 1.0d-12) error stop 8
    end do
    if (m_s1%a /= 10 .or. abs(m_s1%b - 1.5d0) > 1.0d-12 .or. .not. m_s1%flag) error stop 9
    if (m_s1%tag /= "abcd" .or. any(m_s1%vals /= [1, 2, 3])) error stop 10
    if (m_s2%a /= 20 .or. abs(m_s2%b - 2.5d0) > 1.0d-12 .or. m_s2%flag) error stop 11
    if (m_s2%tag /= "xyzw" .or. any(m_s2%vals /= [4, 5, 6])) error stop 12

    ! 3. 1D array sections and strided sections with iostat
    do i = 1, 4
        w(i) = run_t(i * 10, real(i, 8) + 0.5d0)
        r(i) = run_t(0, 0.0d0)
    end do
    open(newunit=u, form="unformatted", status="scratch")
    write(u) w(1:2)
    write(u) w(1:4:2)
    rewind(u)
    read(u, iostat=ios) r(1:2)
    if (ios /= 0) error stop 13
    if (r(1)%a /= 10 .or. r(2)%a /= 20) error stop 14
    if (abs(r(1)%b - 1.5d0) > 1.0d-12 .or. abs(r(2)%b - 2.5d0) > 1.0d-12) error stop 15
    read(u, iostat=ios) r(3:4)
    close(u)
    if (ios /= 0) error stop 16
    if (r(3)%a /= 10 .or. r(4)%a /= 30) error stop 17
    if (abs(r(3)%b - 1.5d0) > 1.0d-12 .or. abs(r(4)%b - 3.5d0) > 1.0d-12) error stop 18

    ! 4. 2D section of allocatable derived-type array component with runtime bound
    n = 3
    i_set = 2
    allocate(mk_in%runs(4, 2), mk_out%runs(4, 2))
    do i = 1, 4
        mk_in%runs(i, 1) = run_t(i, real(i, 8))
        mk_in%runs(i, 2) = run_t(100 + i, 10.0d0 + real(i, 8) * 0.25d0)
        mk_out%runs(i, 1) = run_t(0, 0.0d0)
        mk_out%runs(i, 2) = run_t(0, 0.0d0)
    end do
    open(newunit=u, form="unformatted", status="scratch")
    write(u) mk_in%runs(1:n, i_set)
    rewind(u)
    read(u, iostat=ios) mk_out%runs(1:n, i_set)
    close(u)
    if (ios /= 0) error stop 19
    do i = 1, n
        if (mk_out%runs(i, i_set)%a /= 100 + i) error stop 20
        if (abs(mk_out%runs(i, i_set)%b - (10.0d0 + real(i, 8) * 0.25d0)) > 1.0d-12) error stop 21
    end do
    if (mk_out%runs(4, i_set)%a /= 0) error stop 22

    ! 5. Whole allocatable derived-type array
    allocate(dyn_in(n), dyn_out(n))
    do i = 1, n
        dyn_in(i) = run_t(-i, -real(i, 8) * 0.5d0)
        dyn_out(i) = run_t(0, 0.0d0)
    end do
    open(newunit=u, form="unformatted", status="scratch")
    write(u) dyn_in
    rewind(u)
    read(u) dyn_out
    close(u)
    do i = 1, n
        if (dyn_out(i)%a /= -i) error stop 23
        if (abs(dyn_out(i)%b + real(i, 8) * 0.5d0) > 1.0d-12) error stop 24
    end do

    ! 6. Derived type containing only a fixed-size array component with runtime bound
    allocate(ao_in(n), ao_out(n))
    do i = 1, n
        ao_in(i)%v = [i, i + 10, i + 20]
        ao_out(i)%v = 0
    end do
    open(newunit=u, form="unformatted", status="scratch")
    write(u) ao_in
    rewind(u)
    read(u) ao_out
    close(u)
    do i = 1, n
        if (any(ao_out(i)%v /= [i, i + 10, i + 20])) error stop 25
    end do

    ! 7. Derived type with multiple character components of different lengths
    !    (1D and 2D allocatable arrays with runtime bounds)
    allocate(ts_in(n), ts_out(n))
    ts_in(1) = two_str_t("ab", "12345")
    ts_in(2) = two_str_t("cd", "67890")
    ts_in(3) = two_str_t("ef", "vwxyz")
    ts_out = two_str_t("  ", "     ")
    open(newunit=u, form="unformatted", status="scratch")
    write(u) ts_in
    rewind(u)
    read(u, iostat=ios) ts_out
    close(u)
    if (ios /= 0) error stop 26
    do i = 1, n
        if (ts_out(i)%a /= ts_in(i)%a .or. ts_out(i)%b /= ts_in(i)%b) error stop 27
    end do

    m = 2
    allocate(ts2_in(m, m), ts2_out(m, m))
    ts2_in(1, 1) = two_str_t("11", "alpha")
    ts2_in(2, 1) = two_str_t("21", "bravo")
    ts2_in(1, 2) = two_str_t("12", "delta")
    ts2_in(2, 2) = two_str_t("22", "gamma")
    ts2_out = two_str_t("  ", "     ")
    open(newunit=u, form="unformatted", status="scratch")
    write(u) ts2_in
    rewind(u)
    read(u, iostat=ios) ts2_out
    close(u)
    if (ios /= 0) error stop 28
    do j = 1, m
        do i = 1, m
            if (ts2_out(i, j)%a /= ts2_in(i, j)%a .or. &
                ts2_out(i, j)%b /= ts2_in(i, j)%b) error stop 29
        end do
    end do

    ! 8. 2D whole derived-type array (column-major order) and 2D section
    k = 0
    do j = 1, 3
        do i = 1, 2
            k = k + 1
            grid_in(i, j) = run_t(k * 10, real(k, 8) + 0.25d0)
            grid_out(i, j) = run_t(0, 0.0d0)
        end do
    end do
    sub_out = run_t(0, 0.0d0)
    open(newunit=u, form="unformatted", status="scratch")
    write(u) grid_in
    write(u) grid_in(1:2, 2:3)
    rewind(u)
    read(u) grid_out
    read(u) sub_out
    rewind(u)
    read(u) flat_out
    close(u)
    k = 0
    do j = 1, 3
        do i = 1, 2
            k = k + 1
            if (grid_out(i, j)%a /= k * 10) error stop 30
            if (abs(grid_out(i, j)%b - (real(k, 8) + 0.25d0)) > 1.0d-12) error stop 31
            if (flat_out(k)%a /= k * 10) error stop 32
            if (abs(flat_out(k)%b - (real(k, 8) + 0.25d0)) > 1.0d-12) error stop 33
        end do
    end do
    do j = 1, 2
        do i = 1, 2
            if (sub_out(i, j)%a /= grid_in(i, j + 1)%a) error stop 34
            if (abs(sub_out(i, j)%b - grid_in(i, j + 1)%b) > 1.0d-12) error stop 35
        end do
    end do

    ! 9. Non-1-based lower bounds (static and allocatable)
    do i = 0, 2
        lb_in(i) = run_t(100 + i, real(i, 8) - 0.5d0)
        lb_out(i) = run_t(0, 0.0d0)
    end do
    open(newunit=u, form="unformatted", status="scratch")
    write(u) lb_in
    rewind(u)
    read(u) lb_out
    close(u)
    do i = 0, 2
        if (lb_out(i)%a /= 100 + i) error stop 36
        if (abs(lb_out(i)%b - (real(i, 8) - 0.5d0)) > 1.0d-12) error stop 37
    end do

    allocate(dyn_lb_in(-1:1), dyn_lb_out(-1:1))
    do i = -1, 1
        dyn_lb_in(i) = run_t(200 + i, real(i, 8) * 1.5d0)
        dyn_lb_out(i) = run_t(0, 0.0d0)
    end do
    open(newunit=u, form="unformatted", status="scratch")
    write(u) dyn_lb_in
    rewind(u)
    read(u) dyn_lb_out
    close(u)
    do i = -1, 1
        if (dyn_lb_out(i)%a /= 200 + i) error stop 38
        if (abs(dyn_lb_out(i)%b - real(i, 8) * 1.5d0) > 1.0d-12) error stop 39
    end do

    ! 10. Zero-sized derived-type array and section
    allocate(empty_in(0), empty_out(0))
    open(newunit=u, form="unformatted", status="scratch")
    write(u) empty_in
    write(u) lb_in(2:1)
    rewind(u)
    read(u, iostat=ios) empty_out
    if (ios /= 0) error stop 40
    read(u, iostat=ios) lb_out(2:1)
    if (ios /= 0) error stop 41
    close(u)

    ! 11. Formatted READ (list-directed, explicit-format section, and internal file)
    open(newunit=u, form="formatted", status="scratch")
    write(u, *) 1, 1.5d0, 2, 2.5d0, 3, 3.5d0
    write(u, '(2(I4, F6.2))') 10, 10.25d0, 20, 20.75d0
    rewind(u)
    fmt_out = run_t(0, 0.0d0)
    read(u, *) fmt_out
    fmt_sec = run_t(0, 0.0d0)
    read(u, '(2(I4, F6.2))') fmt_sec(2:3)
    close(u)
    do i = 1, 3
        if (fmt_out(i)%a /= i) error stop 42
        if (abs(fmt_out(i)%b - (real(i, 8) + 0.5d0)) > 1.0d-12) error stop 43
    end do
    if (fmt_sec(1)%a /= 0 .or. fmt_sec(4)%a /= 0) error stop 44
    if (fmt_sec(2)%a /= 10 .or. abs(fmt_sec(2)%b - 10.25d0) > 1.0d-12) error stop 45
    if (fmt_sec(3)%a /= 20 .or. abs(fmt_sec(3)%b - 20.75d0) > 1.0d-12) error stop 46

    buf = "7 7.5 8 8.5 9 9.5"
    fmt_out = run_t(0, 0.0d0)
    read(buf, *) fmt_out
    do i = 1, 3
        if (fmt_out(i)%a /= 6 + i) error stop 47
        if (abs(fmt_out(i)%b - (real(6 + i, 8) + 0.5d0)) > 1.0d-12) error stop 48
    end do

    print *, "ok"
end program file_unformatted_derived_type_array_01
