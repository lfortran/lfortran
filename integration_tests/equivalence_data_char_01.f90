! DATA initialization of an EQUIVALENCEd CHARACTER scalar must store into
! the shared storage rather than re-associating its pointer to the literal.
program equivalence_data_char_01
    implicit none

    character(len=4), parameter :: pval = '.rea'

    ! Case 1: character(1) array equivalenced with character(4) scalar
    character(len=1) :: rea(4)
    character(len=4) :: rea4
    equivalence (rea, rea4)
    data rea4 /'.rea'/

    ! Case 2: character(2) array equivalenced with character(4) scalar
    character(len=2) :: rea2(2)
    character(len=4) :: rea4_2
    equivalence (rea2, rea4_2)
    data rea4_2 /'.rea'/

    ! Case 3: non-zero array element offset
    character(len=1) :: buf(6)
    character(len=4) :: view
    equivalence (buf(2), view)
    data view /'.rea'/

    ! Case 4: short string padding and long string truncation
    character(len=1) :: pad_arr(4), trunc_arr(4)
    character(len=4) :: pad_s, trunc_s
    equivalence (pad_arr, pad_s), (trunc_arr, trunc_s)
    data pad_s /'.r'/, trunc_s /'.reaxxx'/

    ! Case 5: PARAMETER constant initializer
    character(len=1) :: p_arr(4)
    character(len=4) :: p_s
    equivalence (p_arr, p_s)
    data p_s /pval/

    ! Case 6: two CHARACTER scalars (DATA on the first / alias side)
    character(len=4) :: sc1, sc2
    equivalence (sc1, sc2)
    data sc1 /'.rea'/

    if (rea4 /= '.rea') error stop 1
    if (rea(1) /= '.' .or. rea(2) /= 'r' .or. &
        rea(3) /= 'e' .or. rea(4) /= 'a') error stop 2

    ! Confirm storage association remains intact after DATA initialization
    rea4 = 'wxyz'
    if (rea(1) /= 'w' .or. rea(2) /= 'x' .or. &
        rea(3) /= 'y' .or. rea(4) /= 'z') error stop 3
    rea(2) = 'Z'
    if (rea4 /= 'wZyz') error stop 4

    if (rea4_2 /= '.rea') error stop 5
    if (rea2(1) /= '.r' .or. rea2(2) /= 'ea') error stop 6

    if (view /= '.rea') error stop 7
    if (buf(2) /= '.' .or. buf(3) /= 'r' .or. &
        buf(4) /= 'e' .or. buf(5) /= 'a') error stop 8

    if (pad_s /= '.r  ') error stop 9
    if (pad_arr(1) /= '.' .or. pad_arr(2) /= 'r' .or. &
        pad_arr(3) /= ' ' .or. pad_arr(4) /= ' ') error stop 10
    if (trunc_s /= '.rea') error stop 11
    if (trunc_arr(1) /= '.' .or. trunc_arr(2) /= 'r' .or. &
        trunc_arr(3) /= 'e' .or. trunc_arr(4) /= 'a') error stop 12

    if (p_s /= '.rea') error stop 13
    if (p_arr(1) /= '.' .or. p_arr(2) /= 'r' .or. &
        p_arr(3) /= 'e' .or. p_arr(4) /= 'a') error stop 14

    if (sc1 /= '.rea' .or. sc2 /= '.rea') error stop 15
    sc2 = 'done'
    if (sc1 /= 'done') error stop 16

    call sub_char1()
    call sub_char2()
    call sub_scalars()

    print *, 'PASS'

contains

    subroutine sub_char1()
        character(len=1) :: a(4)
        character(len=4) :: s
        equivalence (a, s)
        data s /'.rea'/

        if (s /= '.rea') error stop 17
        if (a(1) /= '.' .or. a(2) /= 'r' .or. &
            a(3) /= 'e' .or. a(4) /= 'a') error stop 18
    end subroutine

    subroutine sub_char2()
        character(len=2) :: a2(2)
        character(len=4) :: s
        equivalence (a2, s)
        data s /'.rea'/

        if (s /= '.rea') error stop 19
        if (a2(1) /= '.r' .or. a2(2) /= 'ea') error stop 20
    end subroutine

    subroutine sub_scalars()
        character(len=4) :: s1, s2
        equivalence (s1, s2)
        data s1 /'.rea'/

        if (s1 /= '.rea' .or. s2 /= '.rea') error stop 21
    end subroutine

end program equivalence_data_char_01
