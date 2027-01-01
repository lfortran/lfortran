program class_star_array_assign_01
    implicit none

    type :: base
        integer :: a
    end type

    type, extends(base) :: ext
        integer :: b
    end type

    type :: tagged_entry
        class(*), allocatable :: raw(:)
    end type

    type(tagged_entry) :: tmp
    class(*), allocatable :: upoly(:)
    class(base), allocatable :: poly(:)
    real(8) :: mat(3, 4), vec(5)
    type(ext) :: emat(2, 2)
    integer :: i, j

    do j = 1, 4
        do i = 1, 3
            mat(i, j) = real(i + (j - 1) * 3, 8)
        end do
    end do

    ! Unallocated class(*) component assigned from reshape()
    tmp%raw = reshape(mat, [size(mat)])
    select type (raw => tmp%raw)
    type is (real(8))
        if (size(raw) /= 12) error stop 1
        do i = 1, 12
            if (abs(raw(i) - real(i, 8)) > 1.0d-12) error stop 2
        end do
    class default
        error stop 3
    end select

    ! Reallocation with different shape and pack()
    vec = [1.0d0, -2.0d0, 3.0d0, -4.0d0, 5.0d0]
    tmp%raw = pack(vec, vec > 0.0d0)
    select type (raw => tmp%raw)
    type is (real(8))
        if (size(raw) /= 3) error stop 4
        if (abs(raw(1) - 1.0d0) > 1.0d-12) error stop 5
        if (abs(raw(2) - 3.0d0) > 1.0d-12) error stop 6
        if (abs(raw(3) - 5.0d0) > 1.0d-12) error stop 7
    class default
        error stop 8
    end select

    ! Reallocation with different dynamic type (integer) from reshape()
    tmp%raw = reshape([10, 20, 30, 40], [4])
    select type (raw => tmp%raw)
    type is (integer)
        if (size(raw) /= 4) error stop 9
        if (any(raw /= [10, 20, 30, 40])) error stop 10
    class default
        error stop 11
    end select

    ! Pre-allocated standalone class(*) array assigned from reshape()
    allocate(real(8) :: upoly(12))
    upoly = reshape(mat, [size(mat)])
    select type (raw => upoly)
    type is (real(8))
        if (size(raw) /= 12) error stop 12
        if (abs(raw(12) - 12.0d0) > 1.0d-12) error stop 13
    class default
        error stop 14
    end select

    ! Polymorphic class(base) allocatable array assigned from reshape() of extended type
    emat(1, 1) = ext(1, 10)
    emat(2, 1) = ext(2, 20)
    emat(1, 2) = ext(3, 30)
    emat(2, 2) = ext(4, 40)
    poly = reshape(emat, [4])
    select type (p => poly)
    type is (ext)
        if (size(p) /= 4) error stop 15
        if (p(1)%a /= 1 .or. p(1)%b /= 10) error stop 16
        if (p(4)%a /= 4 .or. p(4)%b /= 40) error stop 17
    class default
        error stop 18
    end select

    print *, "ok"
end program
