program fortplate_main
    !! fortplate expand|check OUT_DIR FILE.f90t...
    use fortplate, only: fortplate_run
    use fortplate_source, only: line_t
    implicit none
    type(line_t), allocatable :: files(:)
    character(len=:), allocatable :: mode, out_dir
    integer :: n, k
    logical :: ok
    n = command_argument_count()
    if (n < 2) call usage()
    mode = arg(1)
    if (mode /= "expand" .and. mode /= "check") call usage()
    out_dir = arg(2)
    allocate (files(n - 2))
    do k = 3, n
        files(k - 2)%s = arg(k)
    end do
    call fortplate_run(mode, out_dir, files, ok)
    if (.not. ok) error stop 1
contains
    function arg(k) result(s)
        integer, intent(in) :: k
        character(len=:), allocatable :: s
        integer :: length
        call get_command_argument(k, length=length)
        allocate (character(len=length) :: s)
        call get_command_argument(k, s)
    end function arg
    subroutine usage()
        write (0, '(a)') "usage: fortplate expand|check OUT_DIR FILE.f90t..."
        error stop 2
    end subroutine usage
end program fortplate_main
