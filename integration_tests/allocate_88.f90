! A long ALLOCATE/DEALLOCATE statement with 30 derived-type array components
! and nested component/function bound expressions. Because `allocate` and
! `deallocate` are also valid identifiers, the GLR parser keeps the statement
! and array-assignment parses alive in parallel until the closing `)`, which
! previously exhausted Bison's default YYMAXDEPTH (10000).
program allocate_88
    implicit none

    type :: grid_t
        integer :: is(2)
        integer :: ie(2)
    end type grid_t

    type :: sys_t
        type(grid_t) :: mg
    end type sys_t

    type :: field_t
        integer :: iobs(2)
        integer, allocatable :: a1(:,:,:,:,:), a2(:,:,:,:,:), a3(:,:,:,:,:)
        integer, allocatable :: a4(:,:,:,:,:), a5(:,:,:,:,:), a6(:,:,:,:,:)
        integer, allocatable :: a7(:,:,:,:,:), a8(:,:,:,:,:), a9(:,:,:,:,:)
        integer, allocatable :: a10(:,:,:,:,:), a11(:,:,:,:,:), a12(:,:,:,:,:)
        integer, allocatable :: a13(:,:,:,:,:), a14(:,:,:,:,:), a15(:,:,:,:,:)
        integer, allocatable :: a16(:,:,:,:,:), a17(:,:,:,:,:), a18(:,:,:,:,:)
        integer, allocatable :: a19(:,:,:,:,:), a20(:,:,:,:,:), a21(:,:,:,:,:)
        integer, allocatable :: a22(:,:,:,:,:), a23(:,:,:,:,:), a24(:,:,:,:,:)
        integer, allocatable :: a25(:,:,:,:,:), a26(:,:,:,:,:), a27(:,:,:,:,:)
        integer, allocatable :: a28(:,:,:,:,:), a29(:,:,:,:,:), a30(:,:,:,:,:)
    end type field_t

    type(sys_t) :: fs
    type(field_t) :: fe
    integer :: obs_num_em

    fs%mg%is = [1, 2]
    fs%mg%ie = [2, 3]
    fe%iobs = [1, 2]
    obs_num_em = 2

    allocate( &
        fe%a1(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a2(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a3(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a4(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a5(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a6(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a7(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a8(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a9(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a10(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a11(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a12(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a13(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a14(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a15(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a16(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a17(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a18(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a19(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a20(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a21(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a22(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a23(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a24(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a25(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a26(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a27(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a28(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a29(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2), &
        fe%a30(fs%mg%is(1):fs%mg%ie(1), fs%mg%is(2):fs%mg%ie(2), obs_num_em, maxval(fe%iobs(:)), 2) )

    if (any(shape(fe%a1) /= [2, 2, 2, 2, 2])) error stop
    if (any(lbound(fe%a1) /= [1, 2, 1, 1, 1])) error stop
    if (any(ubound(fe%a1) /= [2, 3, 2, 2, 2])) error stop
    if (any(shape(fe%a30) /= [2, 2, 2, 2, 2])) error stop
    if (any(lbound(fe%a30) /= [1, 2, 1, 1, 1])) error stop
    if (any(ubound(fe%a30) /= [2, 3, 2, 2, 2])) error stop

    fe%a1 = 1
    fe%a15 = 15
    fe%a30 = 30
    if (sum(fe%a1) /= 32) error stop
    if (sum(fe%a15) /= 480) error stop
    if (sum(fe%a30) /= 960) error stop

    deallocate( &
        fe%a1, fe%a2, fe%a3, fe%a4, fe%a5, fe%a6, fe%a7, fe%a8, fe%a9, fe%a10, &
        fe%a11, fe%a12, fe%a13, fe%a14, fe%a15, fe%a16, fe%a17, fe%a18, fe%a19, fe%a20, &
        fe%a21, fe%a22, fe%a23, fe%a24, fe%a25, fe%a26, fe%a27, fe%a28, fe%a29, fe%a30 )

    if (allocated(fe%a1)) error stop
    if (allocated(fe%a30)) error stop
    print *, "ok"
end program allocate_88
