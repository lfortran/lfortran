program arrays_any_pointer_01
    implicit none

    type :: pot_t
        integer, pointer :: ptype(:) => null()
        integer, pointer :: mat(:,:) => null()
        real, pointer :: vals(:) => null()
        logical, pointer :: lmask(:) => null()
    end type

    integer, target :: a(10)
    integer, target, allocatable :: b(:)
    integer, target, allocatable :: a2(:,:)
    real, target :: r(4)
    logical, target :: lm(4)
    integer, pointer :: p(:) => null()
    integer, pointer :: p2(:,:) => null()
    type(pot_t), target :: pots(4)
    type(pot_t), pointer :: pot => null()
    integer :: i, j, k, cnt
    logical :: res

    ! 1. 1D pointer array (contiguous & strided)
    do i = 1, 10
        a(i) = i
    end do
    p => a
    res = any(p == 7)
    if (.not. res) error stop 1
    res = any(p == 99)
    if (res) error stop 2
    res = all(p > 0)
    if (.not. res) error stop 3
    res = all(p < 10)
    if (res) error stop 4
    cnt = count(p > 5)
    if (cnt /= 5) error stop 5

    ! Strided slice: a(1:10:2) = [1, 3, 5, 7, 9]
    p => a(1:10:2)
    res = any(p == 5)
    if (.not. res) error stop 6
    res = any(p == 4)
    if (res) error stop 7
    res = all(mod(p, 2) == 1)
    if (.not. res) error stop 8
    cnt = count(p >= 5)
    if (cnt /= 3) error stop 9

    ! 2. Non-default lower bounds
    allocate(b(-3:4))
    do i = -3, 4
        b(i) = i * 10
    end do
    p => b
    res = any(p == -30)
    if (.not. res) error stop 10
    res = any(p == 40)
    if (.not. res) error stop 11
    res = all(p >= -30 .and. p <= 40)
    if (.not. res) error stop 12
    cnt = count(p < 0)
    if (cnt /= 3) error stop 13

    ! 3. 2D pointer array (non-default lower bounds & strided)
    allocate(a2(-1:2, 5:10))
    do j = 5, 10
        do i = -1, 2
            a2(i, j) = i * 100 + j
        end do
    end do
    p2 => a2
    res = any(p2 == -95)
    if (.not. res) error stop 14
    res = any(p2 == 210)
    if (.not. res) error stop 15
    res = any(p2 == 999)
    if (res) error stop 16
    res = all(p2 >= -95 .and. p2 <= 210)
    if (.not. res) error stop 17
    cnt = count(p2 > 0)
    if (cnt /= 18) error stop 18

    ! 2D strided slice: rows -1, 1; cols 5, 7, 9
    p2 => a2(-1:2:2, 5:10:2)
    res = any(p2 == 107)
    if (.not. res) error stop 19
    res = any(p2 == 106)
    if (res) error stop 20
    res = all(mod(abs(p2), 2) == 1)
    if (.not. res) error stop 21
    cnt = count(p2 > 0)
    if (cnt /= 3) error stop 22

    ! 4. Derived-type pointer components (including .or. chains, non-default bounds, strided, 2D)
    allocate(pots(1)%ptype(-2:2))
    pots(1)%ptype = [-2, -1, 0, 1, 2]
    pots(2)%ptype => a(2:10:3)   ! [2, 5, 8]
    allocate(pots(3)%ptype(0))   ! empty
    allocate(pots(4)%ptype(3))
    pots(4)%ptype = [10, 20, 30]

    pots(1)%mat => a2(-1:2:2, 5:10:2)
    r = [1.0, 2.0, 3.0, 4.0]
    lm = [.true., .false., .true., .true.]
    pots(1)%vals => r(1:4:2)     ! [1.0, 3.0]
    pots(1)%lmask => lm

    ! .or. chain (CP2K pattern)
    cnt = 0
    do k = 1, 4
        res = any(pots(k)%ptype == 5) .or. any(pots(k)%ptype == 6) .or. &
              any(pots(k)%ptype == 7) .or. any(pots(k)%ptype == 20)
        if (res) cnt = cnt + 1
    end do
    if (cnt /= 2) error stop 23

    ! Direct assignment & if-condition on derived-type pointer component
    res = any(pots(1)%ptype == -2)
    if (.not. res) error stop 24
    if (.not. any(pots(2)%ptype == 8)) error stop 25
    if (any(pots(2)%ptype == 6)) error stop 26
    res = all(pots(4)%ptype >= 10) .and. all(pots(2)%ptype > 0)
    if (.not. res) error stop 27
    if (count(pots(1)%ptype >= 0) /= 3) error stop 28
    if (count(pots(2)%ptype > 2) /= 2) error stop 29

    ! 2D pointer component
    if (.not. any(pots(1)%mat == -91)) error stop 30
    if (any(pots(1)%mat == 210)) error stop 31
    if (count(pots(1)%mat < 0) /= 3) error stop 32

    ! Pointer to derived type with pointer component
    pot => pots(2)
    if (.not. any(pot%ptype == 5)) error stop 33
    if (any(pot%ptype == 4)) error stop 34
    if (count(pot%ptype <= 5) /= 2) error stop 35

    ! 5. Empty / size-0 pointer arrays
    if (any(pots(3)%ptype == 0)) error stop 36
    if (.not. all(pots(3)%ptype == 0)) error stop 37
    if (count(pots(3)%ptype == 0) /= 0) error stop 38

    p => a(5:2)
    if (any(p == 1)) error stop 39
    if (.not. all(p == 1)) error stop 40
    if (count(p == 1) /= 0) error stop 41

    ! 6. Other elementwise reductions on pointer components (unary, cast, arithmetic)
    if (.not. any(.not. pots(1)%lmask)) error stop 42
    if (all(pots(1)%lmask)) error stop 43
    if (abs(sum(-pots(1)%vals) - (-4.0)) > 1.0e-6) error stop 44
    if (abs(sum(real(pots(2)%ptype) + 1.0) - 18.0) > 1.0e-6) error stop 45
    if (sum(pots(2)%ptype * 2) /= 30) error stop 46
    if (maxval(pots(2)%ptype + 1) /= 9) error stop 47
    if (minval(pots(2)%ptype - 1) /= 1) error stop 48

    ! 7. Two pointer components with different lower bounds/strides & expression subscript
    k = 1
    if (.not. any(pots(k + 1)%ptype == 5)) error stop 49
    ! pots(2)%ptype is [2, 5, 8] (strided), pots(4)%ptype is [10, 20, 30]
    if (any(pots(2)%ptype == pots(4)%ptype)) error stop 50
    if (.not. all(pots(2)%ptype < pots(4)%ptype)) error stop 51
    if (count(pots(4)%ptype - pots(2)%ptype > 10) /= 2) error stop 52

    deallocate(pots(1)%ptype, pots(3)%ptype, pots(4)%ptype)
    deallocate(b, a2)
    print *, "ok"

end program arrays_any_pointer_01
