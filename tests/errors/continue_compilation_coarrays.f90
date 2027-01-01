program continue_compilation_coarrays; use iso_c_binding, only: c_ptr, c_funptr; use iso_fortran_env, only: team_type, event_type

    ! Test: coindex notation on non-coarray variable should produce error
    integer :: x
    x = x[1]

    ! Test: corank mismatch should produce error
    integer :: B[3,*]
    B[1] = 5

    type :: t
        integer :: x
        integer :: y[3,*]
    end type t
    type(t) :: s
    ! Should error: x is not a coarray
    s%x = s%x[1]
    
    ! Corank = 2, but only 1 coindex provided → ERROR
    s%y[1] = 5

    integer :: z[*], a
    a = z[1:5:2]

    real :: cod[4,*]
    print *,cod[5,1]

    ! ALLOCATE coarray-spec: multiple `*` cobounds -> ERROR
    integer, allocatable :: acoarr[:,:]
    allocate(acoarr[*, *])

    ! ALLOCATE coarray-spec: last cobound must be `*` -> ERROR
    integer, allocatable :: acoarr2[:,:]
    allocate(acoarr2[2, 2])

    ! Assumed codimension `*` must be the last codimension → ERROR
    integer :: w1[*, *]

    ! Assumed codimension `*` not in the last position → ERROR
    integer :: w2[*, 2]

    ! CODIMENSION attribute: last cobound must be `*` → ERROR
    integer, codimension[3, 2] :: w3

    ! last ucobound must be '*' -> ERROR
    real :: w4[4]

    ! last ucobound must be '*' -> ERROR
    real :: w5[2:4]

    ! last ucobound must be '*' -> ERROR
    real, codimension[5] :: w6

    ! last ucobound must be '*' -> ERROR
    real, codimension[2:5] :: w7

    ! C828: a nonallocatable coarray may not have a deferred coshape -> ERROR
    integer :: c828a[:]
    integer :: c828b[:,*]
    integer :: c828c[2,:,*]

    ! C827: an allocatable coarray may not have an explicit coshape -> ERROR
    integer, allocatable :: c827a[*]
    integer, allocatable :: c827b[:,*]
    integer, allocatable :: c827c[:,4,:]
    integer, codimension[2,10,*], allocatable :: c827d

    type(c_ptr) :: cptr_coarr[*]
    type(c_funptr) :: cfunptr_coarr[*]
    type(team_type) :: cteam_coarr[*]
    type(team_type) :: tn_team, tn_team_arr(2)
    integer :: ti_x, ti_a[*], ti_b[2,*]
    integer :: ii_co[*], ii_k
    type(team_type) :: ii_team

    ! the `team` argument of `team_number` must be of type team_type -> ERROR
    print *, team_number(1)
    print *, team_number(team=1)

    ! `team_number` takes at most one argument -> ERROR
    print *, team_number(tn_team, tn_team)

    ! the `team` argument of `team_number` must be a scalar -> ERROR
    print *, team_number(tn_team_arr)

    ! image_index: a positional third argument is a team_type or integer
    ! scalar, `team` is a team_type and `team_number` an integer scalar -> ERROR
    ii_k = image_index(ii_co, [1], 1.0)
    ii_k = image_index(ii_co, [1], [1, 2])
    ii_k = image_index(ii_co, [1], team=ii_team, team_number=1)
    ii_k = image_index(ii_co, [1], team=1.0)
    ii_k = image_index(ii_co, [1], team=1)
    ii_k = image_index(ii_co, [1], team_number=[1, 2])

    ! this_image: argument checks -> ERROR
    print *, this_image(ti_x)
    print *, this_image(ti_b, 3)
    print *, this_image(ti_a, 1.5)
    print *, this_image(ti_b, [1, 2])
    print *, this_image(dim=1)

    ! the `team` argument of an intrinsic must be a scalar -> ERROR
    print *, this_image(tn_team_arr)
    print *, this_image(team=tn_team_arr)
    print *, num_images(tn_team_arr)
    print *, num_images(team=tn_team_arr)

    ! STOP / ERROR STOP code must be a scalar integer or default character
    ! expression -> ERROR
    stop 1.5
    stop .true.
    stop [1, 2]
    stop (1.0, 2.0)
    error stop 1.5
    error stop .true.
    error stop ["a", "b"]
    error stop (1.0, 2.0)

    ! change team: the selector of a coarray association must be a named
    ! coarray that is not coindexed -> ERROR
    type(team_type) :: ct_team
    integer :: ct_x, ct_a[*]
    change team (ct_team, ct_b[*] => ct_x)
    end team
    change team (ct_team, ct_c[*] => ct_a[1])
    end team

    ! change team: a coarray name appears only once in the list -> ERROR
    change team (ct_team, ct_d[*] => ct_a, ct_d[2,*] => ct_a)
    end team

    ! change team: an associate name is not allocatable, even when its
    ! selector is -> ERROR
    integer, allocatable :: ct_alc(:)[:]
    change team (ct_team, ct_e[*] => ct_alc)
        allocate(ct_e(3)[*])
        deallocate(ct_e)
    end team

    ! change team: an associate name is not a pointer -> ERROR
    change team (ct_team, ct_f[*] => ct_a)
        nullify(ct_f)
        ct_f => null()
    end team

    ! events are only supported with --coarray=true -> ERROR
    type(event_type) :: ev[*]
    event post(ev)
    call event_query(ev, ii_k)

end program continue_compilation_coarrays

module cc_coarray_local_m
contains
    subroutine cc_coarray_local_without_save()
        ! a local coarray that is neither allocatable nor saved -> ERROR
        integer :: c[*]
        c = 1
    end subroutine

    subroutine cc_coarray_block_without_save()
        block
            ! the same inside a block construct -> ERROR
            integer :: d[*]
            d = 1
        end block
    end subroutine
end module

module cc_coarray_associate_m
    implicit none
    type :: cc_coarray_associate_t
        integer, allocatable :: c[:]
        integer, allocatable :: v(:)[:]
    end type
contains
    subroutine cc_coarray_associate_allocate()
        integer, allocatable :: c(:)[:]
        allocate(c(3)[*])
        associate (y => c)
            allocate(y(3))
        end associate
    end subroutine
    subroutine cc_coarray_associate_deallocate()
        integer, allocatable :: c(:)[:]
        allocate(c(3)[*])
        associate (y => c)
            deallocate(y)
        end associate
    end subroutine

    subroutine cc_coarray_associate_component_allocate()
        type(cc_coarray_associate_t) :: d
        associate (n => d%c)
            allocate(n[*]) ! error, the associate name `n` is neither allocatable nor a pointer, so it cannot be allocated
        end associate
    end subroutine

    subroutine cc_coarray_associate_variable_subscript()
        type(cc_coarray_associate_t) :: da(2)
        integer :: i
        i = 2
        associate (k => da(i)%c)
            print *, k[1] ! error, the subscript `i` is not constant, which is not supported yet
        end associate
    end subroutine
    subroutine cc_coarray_associate_scalar_subscript()
        integer, allocatable :: m(:, :)[:]
        allocate(m(2, 2)[*])
        associate (r => m(:, 2))
            print *, r(1)[1]
        end associate
    end subroutine
    subroutine cc_coarray_associate_vector_subscript()
        integer, allocatable :: s(:)[:]
        allocate(s(5)[*])
        associate (r => s([1, 3]))
            print *, r(1)[1]
        end associate
    end subroutine

    subroutine cc_coarray_associate_vector_subscript_section()
        integer, allocatable :: s(:, :)[:]
        allocate(s(5, 5)[*])
        associate (r => s([1, 3], 2:3))
            print *, r(1, 1)[1] ! error, r has a vector subscript, so it is not a coarray
        end associate
    end subroutine
    subroutine cc_coarray_associate_section_reference()
        integer, allocatable :: s(:)[:]
        allocate(s(5)[*])
        associate (r => s(2:4))
            print *, r(1:2)[1]
        end associate
    end subroutine
    subroutine cc_coarray_associate_section_range()
        type(cc_coarray_associate_t) :: d
        allocate(d%v(3)[*])
        associate (n => d%v(1:2))
            print *, n(1:2)[1]
        end associate
    end subroutine
end module
