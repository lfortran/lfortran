! Defined formatted input (read(formatted)) child READ statements are
! nonadvancing (F2018 12.6.4.8.3): multiple child formatted or list-directed
! READs share the parent's current record on both internal and external files,
! nested DTIO preserves the record, and an advancing parent finishes the
! record once when the child did not already consume it.
module dtio_read_05_mod
    use iso_fortran_env, only: IOSTAT_EOR, IOSTAT_END
    implicit none

    type :: chunked_t
        character(len=128) :: buf = ""
        integer :: n = 0
    contains
        procedure :: read_chunked
        generic :: read(formatted) => read_chunked
    end type chunked_t

    type :: prefix_t
        character(len=5) :: head = ""
    contains
        procedure :: read_prefix
        generic :: read(formatted) => read_prefix
    end type prefix_t

    type :: nested_t
        type(prefix_t) :: p
        integer :: tail = 0
    contains
        procedure :: read_nested
        generic :: read(formatted) => read_nested
    end type nested_t

    type :: pair_ld_t
        integer :: a = 0
        integer :: b = 0
    contains
        procedure :: read_pair_ld
        generic :: read(formatted) => read_pair_ld
    end type pair_ld_t

contains

    subroutine read_chunked(this, unit, iotype, v_list, iostat, iomsg)
        class(chunked_t), intent(inout) :: this
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        character(len=10) :: chunk
        this%n = 0
        this%buf = ""
        iostat = 0
        do while (iostat == 0)
            chunk = ""
            read(unit, "(A10)", iostat=iostat, iomsg=iomsg) chunk
            if (iostat /= 0 .and. iostat /= IOSTAT_EOR .and. iostat /= IOSTAT_END) return
            if (len_trim(chunk) > 0) then
                this%buf(this%n+1 : this%n+len_trim(chunk)) = trim(chunk)
                this%n = this%n + len_trim(chunk)
            end if
        end do
        iostat = 0
    end subroutine read_chunked

    subroutine read_prefix(this, unit, iotype, v_list, iostat, iomsg)
        class(prefix_t), intent(inout) :: this
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        read(unit, "(A5)", iostat=iostat, iomsg=iomsg) this%head
    end subroutine read_prefix

    subroutine read_nested(this, unit, iotype, v_list, iostat, iomsg)
        class(nested_t), intent(inout) :: this
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        read(unit, "(DT)", iostat=iostat, iomsg=iomsg) this%p
        if (iostat /= 0) return
        read(unit, "(I3)", iostat=iostat, iomsg=iomsg) this%tail
    end subroutine read_nested

    subroutine read_pair_ld(this, unit, iotype, v_list, iostat, iomsg)
        class(pair_ld_t), intent(inout) :: this
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        read(unit, *, iostat=iostat, iomsg=iomsg) this%a
        if (iostat /= 0) return
        read(unit, *, iostat=iostat, iomsg=iomsg) this%b
    end subroutine read_pair_ld

end module dtio_read_05_mod

program dtio_read_05
    use dtio_read_05_mod
    implicit none
    type(chunked_t) :: c
    type(prefix_t) :: p
    type(nested_t) :: n
    type(pair_ld_t) :: pr
    character(len=30) :: s
    character(len=20) :: line2, rest
    integer :: u, ios

    ! 1. Internal file formatted DTIO read with multiple child READs
    s = "1234567890ABCDEFGHIJ12345"
    read(s, "(DT)") c
    if (c%n /= 25) error stop 1
    if (trim(c%buf) /= "1234567890ABCDEFGHIJ12345") error stop 2

    ! 2. External file formatted DTIO read with multiple child READs to EOR
    open(newunit=u, status="scratch")
    write(u, "(A)") "1234567890ABCDEFGHIJ12345"
    rewind(u)
    read(u, "(DT)", iostat=ios) c
    close(u)
    if (ios /= 0 .or. c%n /= 25) error stop 3
    if (trim(c%buf) /= "1234567890ABCDEFGHIJ12345") error stop 4

    ! 3. External file advancing DTIO read that reads only a prefix of record 1
    open(newunit=u, status="scratch")
    write(u, "(A)") "HELLO_IGNORED_TAIL"
    write(u, "(A)") "NEXT_RECORD"
    rewind(u)
    read(u, "(DT)", iostat=ios) p
    if (ios /= 0 .or. p%head /= "HELLO") error stop 6
    read(u, "(A)", iostat=ios) line2
    close(u)
    if (ios /= 0 .or. trim(line2) /= "NEXT_RECORD") error stop 7

    ! 4. External file nonadvancing DTIO read continues in the same record
    open(newunit=u, status="scratch")
    write(u, "(A)") "HELLOREST"
    rewind(u)
    read(u, "(DT)", advance="no", iostat=ios) p
    if (ios /= 0 .or. p%head /= "HELLO") error stop 8
    read(u, "(A4)", iostat=ios) rest
    close(u)
    if (ios /= 0 .or. trim(rest) /= "REST") error stop 9

    ! 5. Nested formatted DTIO read on one record, followed by record 2
    open(newunit=u, status="scratch")
    write(u, "(A)") "ABCDE042TRAILING"
    write(u, "(A)") "AFTER_NESTED"
    rewind(u)
    read(u, "(DT)", iostat=ios) n
    if (ios /= 0 .or. n%p%head /= "ABCDE" .or. n%tail /= 42) error stop 10
    read(u, "(A)", iostat=ios) line2
    close(u)
    if (ios /= 0 .or. trim(line2) /= "AFTER_NESTED") error stop 11

    ! 6. List-directed DTIO read with multiple child list-directed READs on one record
    open(newunit=u, status="scratch")
    write(u, "(A)") "11 22 99"
    write(u, "(A)") "AFTER_LD"
    rewind(u)
    read(u, *, iostat=ios) pr
    if (ios /= 0 .or. pr%a /= 11 .or. pr%b /= 22) error stop 12
    read(u, "(A)", iostat=ios) line2
    close(u)
    if (ios /= 0 .or. trim(line2) /= "AFTER_LD") error stop 13

    print *, "ok"
end program dtio_read_05
