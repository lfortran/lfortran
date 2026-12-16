program inquire_26
    implicit none
    logical :: is_named
    character(len=256) :: fname
    integer :: u

    ! 1. Named connected file: NAMED= without and with NAME=
    open(newunit=u, file="inquire_26_named.dat", status="replace")

    is_named = .false.
    inquire(unit=u, named=is_named)
    if (.not. is_named) error stop 1

    is_named = .false.
    fname = ""
    inquire(unit=u, named=is_named, name=fname)
    if (.not. is_named) error stop 2
    if (len_trim(fname) == 0) error stop 3

    close(u, status="delete")

    ! 2. Closed (previously connected) unit: NAMED= without and with NAME=
    is_named = .true.
    inquire(unit=u, named=is_named)
    if (is_named) error stop 4

    is_named = .true.
    inquire(unit=u, named=is_named, name=fname)
    if (is_named) error stop 5

    ! 3. Never-opened unit: NAMED= without and with NAME=
    is_named = .true.
    inquire(unit=79, named=is_named)
    if (is_named) error stop 6

    is_named = .true.
    inquire(unit=79, named=is_named, name=fname)
    if (is_named) error stop 7

    ! 4. Scratch file: NAMED= without and with NAME=
    open(newunit=u, status="scratch")

    is_named = .true.
    inquire(unit=u, named=is_named)
    if (is_named) error stop 8

    is_named = .true.
    inquire(unit=u, named=is_named, name=fname)
    if (is_named) error stop 9

    close(u)

    ! 5. INQUIRE by FILE= for existing and non-existent files
    open(newunit=u, file="inquire_26_file.dat", status="replace")
    close(u)

    is_named = .false.
    inquire(file="inquire_26_file.dat", named=is_named)
    if (.not. is_named) error stop 10

    open(newunit=u, file="inquire_26_file.dat", status="old")
    close(u, status="delete")

    is_named = .false.
    inquire(file="inquire_26_missing.dat", named=is_named)
    if (.not. is_named) error stop 11

    print *, "ok"
end program inquire_26
