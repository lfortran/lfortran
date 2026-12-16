program file_unformatted_derived_type_array_02
    use file_unformatted_derived_type_array_02_types, only: marker_t, ext_run_t
    use file_unformatted_derived_type_array_02_io, only: &
        write_marker_section, read_marker_section, &
        write_marker_whole, read_marker_whole, &
        write_ext_runs, read_ext_runs
    implicit none

    type(marker_t) :: m
    type(ext_run_t) :: ext_in(2), ext_out(2)
    integer :: u

    allocate(m%runs(3))
    m%runs(1)%first_step = 10
    m%runs(1)%meta%tag = 101
    m%runs(1)%meta%weight = 1.5d0
    m%runs(2)%first_step = 20
    m%runs(2)%meta%tag = 202
    m%runs(2)%meta%weight = 2.5d0
    m%runs(3)%first_step = 30
    m%runs(3)%meta%tag = 303
    m%runs(3)%meta%weight = 3.5d0

    m%fixed_runs(1)%first_step = 40
    m%fixed_runs(1)%meta%tag = 404
    m%fixed_runs(1)%meta%weight = 4.25d0
    m%fixed_runs(2)%first_step = 50
    m%fixed_runs(2)%meta%tag = 505
    m%fixed_runs(2)%meta%weight = 5.25d0

    ext_in(1)%first_step = 60
    ext_in(1)%meta%tag = 606
    ext_in(1)%meta%weight = 6.5d0
    ext_in(1)%extra = 6000
    ext_in(2)%first_step = 70
    ext_in(2)%meta%tag = 707
    ext_in(2)%meta%weight = 7.5d0
    ext_in(2)%extra = 7000

    open(newunit=u, status='scratch', form='unformatted')
    call write_marker_section(u, m, 2)
    call write_marker_whole(u, m)
    call write_ext_runs(u, ext_in)
    rewind(u)

    m%runs(1)%first_step = 0
    m%runs(1)%meta%tag = 0
    m%runs(1)%meta%weight = 0.0d0
    m%runs(2)%first_step = 0
    m%runs(2)%meta%tag = 0
    m%runs(2)%meta%weight = 0.0d0
    m%fixed_runs(1)%first_step = 0
    m%fixed_runs(1)%meta%tag = 0
    m%fixed_runs(1)%meta%weight = 0.0d0
    m%fixed_runs(2)%first_step = 0
    m%fixed_runs(2)%meta%tag = 0
    m%fixed_runs(2)%meta%weight = 0.0d0

    call read_marker_section(u, m, 2)
    call read_marker_whole(u, m)
    call read_ext_runs(u, ext_out)
    close(u)

    if (m%runs(1)%first_step /= 10) error stop 1
    if (m%runs(1)%meta%tag /= 101) error stop 2
    if (abs(m%runs(1)%meta%weight - 1.5d0) > 1.0d-12) error stop 3
    if (m%runs(2)%first_step /= 20) error stop 4
    if (m%runs(2)%meta%tag /= 202) error stop 5
    if (abs(m%runs(2)%meta%weight - 2.5d0) > 1.0d-12) error stop 6
    if (m%runs(3)%first_step /= 30) error stop 7

    if (m%fixed_runs(1)%first_step /= 40) error stop 8
    if (m%fixed_runs(1)%meta%tag /= 404) error stop 9
    if (abs(m%fixed_runs(1)%meta%weight - 4.25d0) > 1.0d-12) error stop 10
    if (m%fixed_runs(2)%first_step /= 50) error stop 11
    if (m%fixed_runs(2)%meta%tag /= 505) error stop 12
    if (abs(m%fixed_runs(2)%meta%weight - 5.25d0) > 1.0d-12) error stop 13

    if (ext_out(1)%first_step /= 60) error stop 14
    if (ext_out(1)%meta%tag /= 606) error stop 15
    if (abs(ext_out(1)%meta%weight - 6.5d0) > 1.0d-12) error stop 16
    if (ext_out(1)%extra /= 6000) error stop 17
    if (ext_out(2)%first_step /= 70) error stop 18
    if (ext_out(2)%meta%tag /= 707) error stop 19
    if (abs(ext_out(2)%meta%weight - 7.5d0) > 1.0d-12) error stop 20
    if (ext_out(2)%extra /= 7000) error stop 21

    print *, "ok"
end program file_unformatted_derived_type_array_02
