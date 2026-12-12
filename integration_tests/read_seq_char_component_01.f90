module read_seq_char_component_01_mod
    use iso_c_binding, only: c_char
    implicit none

    type :: seq_t
        sequence
        character(len=8) :: name
    end type seq_t

    type :: seq_tag_t
        sequence
        character(len=4) :: tag
    end type seq_tag_t

    type, bind(c) :: bindc_t
        character(kind=c_char) :: ch
    end type bindc_t

    type :: dtio_seq_t
        sequence
        character(len=5) :: raw
    end type dtio_seq_t

    interface read(formatted)
        module procedure read_dtio_seq
    end interface

contains

    subroutine read_dtio_seq(dtv, unit, iotype, v_list, iostat, iomsg)
        type(dtio_seq_t), intent(inout) :: dtv
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        if (len(iotype) < 0 .or. size(v_list) < 0) error stop
        read(unit, '(a5)', iostat=iostat, iomsg=iomsg) dtv%raw
    end subroutine read_dtio_seq

end module read_seq_char_component_01_mod

program read_seq_char_component_01
    use read_seq_char_component_01_mod
    implicit none

    type(seq_t) :: g
    type(seq_tag_t) :: arr(2)
    type(bindc_t) :: b
    type(dtio_seq_t) :: d
    character(len=8) :: c, out
    character(len=16) :: c2
    integer :: u, i, ios

    ! 1. Internal formatted and list-directed READ into sequence char component
    c = 'abcdefgh'
    g%name = ''
    read(c, '(a)') g%name
    if (g%name /= 'abcdefgh') error stop 1

    c = 'hello   '
    g%name = ''
    read(c, *) g%name
    if (g%name /= 'hello   ') error stop 2

    ! 2. Internal formatted and list-directed READ into bind(c) char component
    c = 'Z       '
    b%ch = ' '
    read(c, '(a1)') b%ch
    if (b%ch /= 'Z') error stop 3

    c = 'Q       '
    b%ch = ' '
    read(c, *) b%ch
    if (b%ch /= 'Q') error stop 4

    ! 3. Internal file unit is a sequence char component
    g%name = '12345678'
    out = ''
    read(g%name, '(a)') out
    if (out /= '12345678') error stop 5

    g%name = 'word    '
    out = ''
    read(g%name, *) out
    if (out /= 'word    ') error stop 6

    ! 4. Implied-do formatted and list-directed READ into array of sequence types
    c2 = 'ABCD1234        '
    arr(1)%tag = ''
    arr(2)%tag = ''
    read(c2, '(2a4)') (arr(i)%tag, i = 1, 2)
    if (arr(1)%tag /= 'ABCD' .or. arr(2)%tag /= '1234') error stop 7

    c2 = 'WXYZ 6789       '
    arr(1)%tag = ''
    arr(2)%tag = ''
    read(c2, *) (arr(i)%tag, i = 1, 2)
    if (arr(1)%tag /= 'WXYZ' .or. arr(2)%tag /= '6789') error stop 8

    ! 5. External file formatted and list-directed READ into sequence and bind(c)
    open(newunit=u, status='scratch', form='formatted')
    write(u, '(a)') 'pqrstuvw'
    write(u, '(a)') 'xy12'
    write(u, '(a)') 'K'
    write(u, '(a)') 'M'
    write(u, '(a)') 'abcde'
    write(u, '(a)') 'P1Q2'
    write(u, '(a)') 'R3 S4'
    rewind(u)

    g%name = ''
    read(u, '(a8)') g%name
    if (g%name /= 'pqrstuvw') error stop 9

    g%name = ''
    read(u, *) g%name
    if (g%name /= 'xy12    ') error stop 10

    b%ch = ' '
    read(u, '(a1)') b%ch
    if (b%ch /= 'K') error stop 11

    b%ch = ' '
    read(u, *) b%ch
    if (b%ch /= 'M') error stop 12

    ! 6. DTIO read(formatted) into sequence char component (external file)
    d%raw = ''
    read(u, '(dt)', iostat=ios) d
    if (ios /= 0 .or. d%raw /= 'abcde') error stop 13

    ! 7. External file implied-do formatted and list-directed READ
    arr(1)%tag = ''
    arr(2)%tag = ''
    read(u, '(2a2)') (arr(i)%tag, i = 1, 2)
    if (arr(1)%tag /= 'P1  ' .or. arr(2)%tag /= 'Q2  ') error stop 14

    arr(1)%tag = ''
    arr(2)%tag = ''
    read(u, *) (arr(i)%tag, i = 1, 2)
    if (arr(1)%tag /= 'R3  ' .or. arr(2)%tag /= 'S4  ') error stop 15

    close(u)

    ! 8. DTIO read(formatted) into sequence char component (internal file)
    c = '98765   '
    d%raw = ''
    read(c, '(dt)', iostat=ios) d
    if (ios /= 0 .or. d%raw /= '98765') error stop 16

    print *, 'ok'
end program read_seq_char_component_01
