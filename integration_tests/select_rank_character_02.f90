module select_rank_character_02_m
    implicit none
contains
    subroutine dealloc_char_select_rank(array)
        character(len=*), dimension(..), allocatable, intent(inout) :: array
        select rank (array)
        rank (1)
            deallocate(array)
        rank (2)
            deallocate(array)
        rank (3)
            deallocate(array)
        rank default
            error stop 100
        end select
    end subroutine

    subroutine dealloc_char_stat(array, istat, msg)
        character(len=*), dimension(..), allocatable, intent(inout) :: array
        integer, intent(out) :: istat
        character(len=*), intent(out) :: msg
        istat = -1
        msg = ""
        select rank (array)
        rank (1)
            deallocate(array, stat=istat, errmsg=msg)
        rank (2)
            deallocate(array, stat=istat, errmsg=msg)
        rank (3)
            deallocate(array, stat=istat, errmsg=msg)
        rank default
            error stop 101
        end select
    end subroutine

    subroutine dealloc_deferred_char(array, istat, msg)
        character(len=:), dimension(..), allocatable, intent(inout) :: array
        integer, intent(out) :: istat
        character(len=*), intent(out) :: msg
        istat = -1
        msg = ""
        select rank (array)
        rank (1)
            deallocate(array, stat=istat, errmsg=msg)
        rank (2)
            deallocate(array, stat=istat, errmsg=msg)
        rank (3)
            deallocate(array, stat=istat, errmsg=msg)
        rank default
            error stop 102
        end select
    end subroutine
end module

program select_rank_character_02
    use select_rank_character_02_m
    implicit none
    character(len=5), allocatable :: a1(:), a2(:,:), a3(:,:,:)
    character(len=:), allocatable :: d1(:), d2(:,:), d3(:,:,:)
    integer :: istat
    character(len=128) :: msg

    ! Fixed-length character arrays without stat/errmsg
    allocate(a1(3))
    a1 = "hello"
    call dealloc_char_select_rank(a1)
    if (allocated(a1)) error stop 1

    allocate(a2(2, 3))
    a2 = "world"
    call dealloc_char_select_rank(a2)
    if (allocated(a2)) error stop 2

    allocate(a3(2, 2, 2))
    a3 = "abcde"
    call dealloc_char_select_rank(a3)
    if (allocated(a3)) error stop 3

    ! Fixed-length character arrays with stat/errmsg (allocated)
    allocate(a1(4))
    a1 = "12345"
    call dealloc_char_stat(a1, istat, msg)
    if (allocated(a1)) error stop 4
    if (istat /= 0) error stop 5

    allocate(a2(3, 2))
    a2 = "67890"
    call dealloc_char_stat(a2, istat, msg)
    if (allocated(a2)) error stop 6
    if (istat /= 0) error stop 7

    allocate(a3(2, 1, 3))
    a3 = "qwert"
    call dealloc_char_stat(a3, istat, msg)
    if (allocated(a3)) error stop 8
    if (istat /= 0) error stop 9

    ! Deallocating already-unallocated assumed-rank character arrays with stat/errmsg
    call dealloc_char_stat(a1, istat, msg)
    if (allocated(a1)) error stop 10
    if (istat == 0) error stop 11
    if (len_trim(msg) == 0) error stop 12

    call dealloc_char_stat(a2, istat, msg)
    if (allocated(a2)) error stop 13
    if (istat == 0) error stop 14
    if (len_trim(msg) == 0) error stop 15

    ! Deferred-length character arrays
    allocate(character(len=4) :: d1(3))
    d1 = "abcd"
    call dealloc_deferred_char(d1, istat, msg)
    if (allocated(d1)) error stop 20
    if (istat /= 0) error stop 21

    ! Re-allocate deferred-length array with a different length
    allocate(character(len=7) :: d1(2))
    d1 = "1234567"
    if (len(d1) /= 7) error stop 22
    call dealloc_deferred_char(d1, istat, msg)
    if (allocated(d1)) error stop 23
    if (istat /= 0) error stop 24

    allocate(character(len=3) :: d2(2, 2))
    d2 = "xyz"
    call dealloc_deferred_char(d2, istat, msg)
    if (allocated(d2)) error stop 25
    if (istat /= 0) error stop 26

    allocate(character(len=2) :: d3(2, 2, 2))
    d3 = "hi"
    call dealloc_deferred_char(d3, istat, msg)
    if (allocated(d3)) error stop 27
    if (istat /= 0) error stop 28

    ! Unallocated deferred-length character array
    call dealloc_deferred_char(d1, istat, msg)
    if (allocated(d1)) error stop 29
    if (istat == 0) error stop 30
    if (len_trim(msg) == 0) error stop 31

    print *, "ok"
end program
