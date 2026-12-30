module read_144_m
    implicit none
    type :: t_real_ptr
        integer :: n1, n2, n3
        real(8), pointer :: a(:,:,:) => null()
    end type
    type :: t_int_ptr
        integer :: n1, n2
        integer, pointer :: ia(:,:) => null()
    end type
contains
    subroutine read_from_unit(this, nf, fmt)
        type(t_real_ptr), intent(inout) :: this
        integer, intent(in) :: nf
        character(len=*), intent(in) :: fmt
        integer :: i, j, k
        read(nf, fmt) (((this%a(i, j, k), i=1,this%n1), j=1,this%n2), k=1,this%n3)
        if (i /= this%n1 + 1 .or. j /= this%n2 + 1 .or. k /= this%n3 + 1) error stop 10
    end subroutine
end module

program read_144
    ! Formatted READ with nested implied-do loops into a POINTER component of
    ! a derived type whose loop bounds are distinct components of the same
    ! derived type (both internal file and external unit with runtime format).
    use read_144_m
    implicit none
    type(t_real_ptr) :: this
    type(t_int_ptr) :: ip
    integer :: i, j, k, nf
    character(len=200) :: buf
    character(len=32) :: fmt
    real(8) :: expected(2, 2, 2)

    this%n1 = 2; this%n2 = 2; this%n3 = 2
    allocate(this%a(2, 2, 2))
    expected = reshape([1.0d0, 2.0d0, 3.0d0, 4.0d0, &
                        5.0d0, 6.0d0, 7.0d0, 8.0d0], [2, 2, 2])

    ! 1. Internal file with real(8) pointer component and integer component bounds
    this%a = 0.0d0
    buf = "1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0"
    read(buf, '(8f4.1)') (((this%a(i, j, k), i=1,this%n1), j=1,this%n2), k=1,this%n3)
    if (any(abs(this%a - expected) > 1.0d-12)) error stop 1
    if (i /= 3 .or. j /= 3 .or. k /= 3) error stop 2

    ! 2. External scratch unit with runtime format and dummy argument derived type
    this%a = 0.0d0
    fmt = '(4f5.1)'
    open(newunit=nf, status='scratch')
    write(nf, fmt) 1.0d0, 2.0d0, 3.0d0, 4.0d0
    write(nf, fmt) 5.0d0, 6.0d0, 7.0d0, 8.0d0
    rewind(nf)
    call read_from_unit(this, nf, fmt)
    close(nf)
    if (any(abs(this%a - expected) > 1.0d-12)) error stop 3

    ! 3. Local non-TARGET derived type with integer pointer component and
    !    integer component bounds
    ip%n1 = 2; ip%n2 = 2
    allocate(ip%ia(2, 2))
    ip%ia = 0
    buf = "10 20 30 40"
    read(buf, '(4i3)') ((ip%ia(i, j), i=1,ip%n1), j=1,ip%n2)
    if (any(ip%ia /= reshape([10, 20, 30, 40], [2, 2]))) error stop 4
    if (i /= 3 .or. j /= 3) error stop 5

    deallocate(this%a)
    deallocate(ip%ia)
    print *, "ok"
end program
