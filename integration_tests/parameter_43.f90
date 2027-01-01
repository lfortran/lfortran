module parameter_43_svn
    implicit none
    character(len=*), parameter :: svn_revision = "$Revision: 123 $"
end module parameter_43_svn

module parameter_43_bqcd
    use parameter_43_svn
    implicit none
    integer, parameter, private :: n = len(svn_revision)
    character(len=n), parameter :: prog_revision = &
        " (revision" // trim(svn_revision(11:n-1)) // ")"
    character(len=*), parameter :: rev_num = trim(svn_revision(11:n-1))
    integer, parameter :: rev_num_len = len(trim(svn_revision(11:n-1)))
    character(len=*), parameter :: tail_slice = svn_revision(11:)
    character(len=*), parameter :: head_slice = svn_revision(:10)
    character(len=*), parameter :: full_slice = svn_revision(1:n)
    character(len=*), parameter :: empty_slice = svn_revision(12:10)
end module parameter_43_bqcd

program parameter_43
    use parameter_43_bqcd
    implicit none
    character(len=*), parameter :: reexported_slice = trim(svn_revision(11:15))

    if (len(prog_revision) /= 16) error stop 1
    if (prog_revision /= " (revision 123) ") error stop 2
    if (rev_num_len /= 4) error stop 3
    if (len(rev_num) /= 4) error stop 4
    if (rev_num /= " 123") error stop 5
    if (len(tail_slice) /= 6) error stop 6
    if (tail_slice /= " 123 $") error stop 7
    if (len(head_slice) /= 10) error stop 8
    if (head_slice /= "$Revision:") error stop 9
    if (len(full_slice) /= 16) error stop 10
    if (full_slice /= "$Revision: 123 $") error stop 11
    if (len(empty_slice) /= 0) error stop 12
    if (empty_slice /= "") error stop 13
    if (len(reexported_slice) /= 4) error stop 14
    if (reexported_slice /= " 123") error stop 15
    print *, "ok"
end program parameter_43
