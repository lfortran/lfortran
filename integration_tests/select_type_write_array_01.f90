module m_select_type_write_array_01
    use iso_fortran_env, only: int32, real32, real64
    implicit none
    type :: buffer_t
        character(len=:), allocatable :: buf(:)
    end type
contains
    subroutine write_1d(arg, fmt, b, ios)
        class(*), intent(in) :: arg(:)
        character(len=*), intent(in) :: fmt
        type(buffer_t), intent(inout) :: b
        integer, intent(inout) :: ios
        select type (arg)
        type is (integer(int32))
            write(b%buf, fmt, iostat=ios) arg
        type is (real(real32))
            write(b%buf, fmt, iostat=ios) arg
        type is (real(real64))
            write(b%buf, fmt, iostat=ios) arg
        type is (logical)
            write(b%buf, fmt, iostat=ios) arg
        type is (character(len=*))
            write(b%buf, fmt, iostat=ios) arg
        end select
    end subroutine

    subroutine write_2d(arg, fmt, b, ios)
        class(*), intent(in) :: arg(:,:)
        character(len=*), intent(in) :: fmt
        type(buffer_t), intent(inout) :: b
        integer, intent(inout) :: ios
        select type (arg)
        type is (integer(int32))
            write(b%buf, fmt, iostat=ios) arg
        type is (real(real32))
            write(b%buf, fmt, iostat=ios) arg
        end select
    end subroutine
end module

program select_type_write_array_01
    use m_select_type_write_array_01
    use iso_fortran_env, only: real32, real64
    implicit none

    type(buffer_t) :: b
    integer :: ios, i
    real(real32) :: x(3) = [1.2_real32, 2.3_real32, 3.4_real32]
    real(real64) :: d(2) = [1.5_real64, 2.5_real64]
    integer :: a(4) = [1, 2, 3, 4]
    integer :: arr2d(2, 2) = reshape([1, 2, 3, 4], [2, 2])
    logical :: flags(3) = [.true., .false., .true.]
    character(len=3) :: strs(3) = ['aaa', 'bbb', 'ccc']
    character(len=16) :: rec1(1), rec2(2), rec3(3)

    ! Plain array written to 1-element character array internal file
    rec1 = ''
    write(rec1, '(4(i1,:,"-"))') a
    if (trim(rec1(1)) /= '1-2-3-4') error stop 1

    ! Multi-record internal write: 2 elements per record across 2 records
    rec2 = ''
    write(rec2, '(2(i2))') a
    if (trim(rec2(1)) /= ' 1 2') error stop 2
    if (trim(rec2(2)) /= ' 3 4') error stop 3

    ! Multiple output items to character array internal file
    rec1 = ''
    write(rec1, '(2i2,1x,2i2)') a(1:2), a(3:4)
    if (trim(rec1(1)) /= ' 1 2  3 4') error stop 4

    ! Implied-do loop to 1-element character array internal file
    rec1 = ''
    write(rec1, '(3(i1,:,","))') (a(i), i=1,3)
    if (trim(rec1(1)) /= '1,2,3') error stop 5

    ! Array section internal file with multiple elements per record
    rec3 = 'xxxx'
    write(rec3(2:3), '(2(i2))') a
    if (trim(rec3(1)) /= 'xxxx') error stop 6
    if (trim(rec3(2)) /= ' 1 2') error stop 7
    if (trim(rec3(3)) /= ' 3 4') error stop 8

    ! class(*) 1D and 2D arrays inside select type written to allocatable char array
    allocate(character(32) :: b%buf(1))

    b%buf(1) = ''
    call write_1d(x, '(4(f3.1,1x))', b, ios)
    if (ios /= 0 .or. trim(b%buf(1)) /= '1.2 2.3 3.4') error stop 9

    b%buf(1) = ''
    call write_1d([1, 2, 3, 4, 5], '(5(i1.1,:,"-"))', b, ios)
    if (ios /= 0 .or. trim(b%buf(1)) /= '1-2-3-4-5') error stop 10

    b%buf(1) = ''
    call write_1d(d, '(2(f3.1,1x))', b, ios)
    if (ios /= 0 .or. trim(b%buf(1)) /= '1.5 2.5') error stop 11

    b%buf(1) = ''
    call write_1d(flags, '(3(l1,1x))', b, ios)
    if (ios /= 0 .or. trim(b%buf(1)) /= 'T F T') error stop 12

    b%buf(1) = ''
    call write_1d(strs, '(3(a,1x))', b, ios)
    if (ios /= 0 .or. trim(b%buf(1)) /= 'aaa bbb ccc') error stop 13

    b%buf(1) = ''
    call write_2d(arr2d, '(4(i1,:," "))', b, ios)
    if (ios /= 0 .or. trim(b%buf(1)) /= '1 2 3 4') error stop 14

    print *, 'ok'
end program
