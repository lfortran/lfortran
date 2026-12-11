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

    type(simple_t) :: s_in(3), s_out(3)
    type(mixed_t) :: m_in(2), m_out(2), m_s1, m_s2
    type(run_t) :: w(4), r(4)
    type(run_t), allocatable :: dyn_in(:), dyn_out(:)
    type(marker_t) :: mk_in, mk_out
    type(arr_only_t), allocatable :: ao_in(:), ao_out(:)
    integer :: u, ios, i, n, i_set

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

    print *, "ok"
end program file_unformatted_derived_type_array_01
