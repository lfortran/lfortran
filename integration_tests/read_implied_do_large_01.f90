program read_implied_do_large_01
    ! READ with constant-bound implied-do loops and many values must not
    ! unroll at compile time, including when the READ contains derived types,
    ! pointer components, or array sections outside the loops.
    implicit none

    integer, parameter :: dp = kind(1.0d0)
    integer, parameter :: nx = 400, ny = 300, nlong = 4000

    type :: sample_t
        integer :: tag
        real(dp) :: weight
    end type

    type :: slot_t
        integer, pointer :: number => null()
    end type

    integer :: lu, i, j, ios, first, last
    real(dp) :: got(nx, ny), want(nx, ny)
    integer :: ids(nlong), head(4)
    real :: short(nlong)
    complex :: cz(1200)
    character(len=3) :: words(1100), marker
    logical :: flags(1100)
    type(sample_t) :: list(1250)
    type(slot_t) :: slots(1200)

    do j = 1, ny
        do i = 1, nx
            want(i, j) = i + j / 128.0_dp
        end do
    end do

    ! Large nested formatted READ (120,000 values)
    open(newunit=lu, status='scratch', form='formatted')
    write(lu, '(7f14.7)') want
    write(lu, '(a)') 'end'
    rewind(lu)
    got = 0.0_dp
    read(lu, '(7f14.7)') ((got(i, j), i=1, nx), j=1, ny)
    if (any(got /= want)) error stop 1
    if (i /= nx + 1 .or. j /= ny + 1) error stop 2
    read(lu, '(a)') marker
    if (marker /= 'end') error stop 3
    close(lu)

    ! Large formatted READ with an array section outside the loop
    open(newunit=lu, status='scratch', form='formatted')
    write(lu, '(4i5)') 10, 20, 30, 40
    write(lu, '(10i7)') (i * 3, i=1, nlong), -5
    rewind(lu)
    head = 0
    ids = 0
    read(lu, '(4i5, /, (10i7))') head(1:4), (ids(i), i=1, nlong), last
    if (any(head /= [10, 20, 30, 40]) .or. last /= -5) error stop 4
    if (i /= nlong + 1) error stop 5
    do i = 1, nlong
        if (ids(i) /= i * 3) error stop 6
    end do
    close(lu)

    ! Large list-directed READ backwards with two items per iteration
    open(newunit=lu, status='scratch', form='formatted')
    do i = nlong, 1, -1
        write(lu, *) 2 * i, i + 0.5
    end do
    rewind(lu)
    read(lu, *) (ids(i), short(i), i=nlong, 1, -1)
    if (i /= 0) error stop 7
    do i = 1, nlong
        if (ids(i) /= 2 * i .or. short(i) /= i + 0.5) error stop 8
    end do
    ! EOF with IOSTAT
    rewind(lu)
    read(lu, *, iostat=ios) (short(i), i=1, nlong), (short(i), i=1, nlong), first
    if (ios >= 0) error stop 9
    close(lu)

    ! Large unformatted READ with array section outside the loop and component in loop
    open(newunit=lu, status='scratch', form='unformatted')
    write(lu) transpose(want)
    write(lu) [1, 2], want(1:250, 1:5)
    rewind(lu)
    got = 0.0_dp
    read(lu) ((got(i, j), j=1, ny), i=1, nx)
    if (any(got /= want)) error stop 10
    list%weight = 0.0_dp
    read(lu) head(1:2), (list(i)%weight, i=1, 1250)
    if (any(head(1:2) /= [1, 2])) error stop 11
    if (any(list%weight /= reshape(want(1:250, 1:5), [1250]))) error stop 12
    close(lu)

    ! Large formatted READ into derived-type elements
    open(newunit=lu, status='scratch', form='formatted')
    do i = 1, 1250
        write(lu, '(i6, f10.2)') i, i * 0.5_dp
    end do
    rewind(lu)
    list%tag = 0
    list%weight = 0.0_dp
    read(lu, '(i6, f10.2)') (list(i), i=1, 1250)
    if (i /= 1251) error stop 18
    do i = 1, 1250
        if (list(i)%tag /= i .or. list(i)%weight /= i * 0.5_dp) error stop 19
    end do
    close(lu)

    ! Large formatted READ into pointer components
    do i = 1, 1200
        allocate(slots(i)%number)
        slots(i)%number = 0
    end do
    open(newunit=lu, status='scratch', form='formatted')
    write(lu, '(10i6)') (i * 5, i=1, 1200)
    rewind(lu)
    read(lu, '(10i6)') (slots(i)%number, i=1, 1200)
    if (i /= 1201) error stop 13
    do i = 1, 1200
        if (slots(i)%number /= i * 5) error stop 14
        deallocate(slots(i)%number)
    end do
    close(lu)

    ! Complex, character, and logical items
    open(newunit=lu, status='scratch', form='formatted')
    write(lu, '(5(2f9.1))') (cmplx(real(i), real(-i)), i=1, 1200)
    write(lu, '(20a3)') (achar(97 + mod(i, 26))//'x'//achar(48 + mod(i, 10)), i=1, 1100)
    write(lu, '(40l2)') (mod(i, 3) == 0, i=1, 1100)
    rewind(lu)
    read(lu, '(5(2f9.1))') (cz(i), i=1, 1200)
    read(lu, '(20a3)') (words(i), i=1, 1100)
    read(lu, '(40l2)') (flags(i), i=1, 1100)
    do i = 1, 1200
        if (cz(i) /= cmplx(real(i), real(-i))) error stop 15
    end do
    do i = 1, 1100
        if (words(i) /= achar(97 + mod(i, 26))//'x'//achar(48 + mod(i, 10))) error stop 16
        if (flags(i) .neqv. (mod(i, 3) == 0)) error stop 17
    end do
    close(lu)

    print *, 'ok'
end program
