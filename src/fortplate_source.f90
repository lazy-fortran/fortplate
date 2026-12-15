module fortplate_source
    !! Free-form source as lines and logical statements: continuation lines
    !! joined, comments removed outside character literals, so that keywords
    !! are recognised on statements while bodies are copied line by line.
    implicit none
    private

    type, public :: line_t
        character(len=:), allocatable :: s
    end type line_t

    type, public :: stmt_t
        !! One statement: its text without comments and continuation marks,
        !! lower case outside literals, and its first and last line.
        character(len=:), allocatable :: text
        integer :: first = 0, last = 0
    end type stmt_t

    public :: read_lines, write_lines, statements, lower, strip_comment, split_top
    public :: is_name_char, starts_word

contains

    subroutine read_lines(path, lines, ok)
        !! Every line of a text file, without line terminators.
        character(*), intent(in) :: path
        type(line_t), allocatable, intent(out) :: lines(:)
        logical, intent(out) :: ok
        character(len=:), allocatable :: data
        integer :: u, n, stat, k, start, count
        open (newunit=u, file=path, access='stream', form='unformatted', status='old', &
            action='read', iostat=stat)
        ok = stat == 0
        allocate (lines(0))
        if (.not. ok) return
        inquire (unit=u, size=n)
        allocate (character(len=n) :: data)
        if (n > 0) read (u, iostat=stat) data
        close (u)
        ok = stat == 0
        if (.not. ok) return
        count = 0
        do k = 1, n
            if (data(k:k) == achar(10)) count = count + 1
        end do
        if (n > 0) then
            if (data(n:n) /= achar(10)) count = count + 1
        end if
        deallocate (lines)
        allocate (lines(count))
        start = 1
        count = 0
        do k = 1, n
            if (data(k:k) == achar(10)) then
                count = count + 1
                lines(count)%s = chomp(data(start:k - 1))
                start = k + 1
            end if
        end do
        if (start <= n) lines(count + 1)%s = chomp(data(start:n))
    end subroutine read_lines

    function chomp(s) result(t)
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        t = s
        if (len(t) > 0) then
            if (t(len(t):len(t)) == achar(13)) t = t(1:len(t) - 1)
        end if
    end function chomp

    subroutine write_lines(path, lines, ok)
        !! The lines with LF terminators.
        character(*), intent(in) :: path
        type(line_t), intent(in) :: lines(:)
        logical, intent(out) :: ok
        integer :: u, stat, k
        open (newunit=u, file=path, access='stream', form='unformatted', status='replace', &
            action='write', iostat=stat)
        ok = stat == 0
        if (.not. ok) return
        do k = 1, size(lines)
            write (u, iostat=stat) lines(k)%s // achar(10)
            if (stat /= 0) ok = .false.
        end do
        close (u)
    end subroutine write_lines

    function strip_comment(s) result(t)
        !! The line up to its comment, literals kept as written.
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer :: k
        character :: quote
        quote = ' '
        do k = 1, len(s)
            if (quote /= ' ') then
                if (s(k:k) == quote) quote = ' '
            else if (s(k:k) == "'" .or. s(k:k) == '"') then
                quote = s(k:k)
            else if (s(k:k) == '!') then
                t = s(1:k - 1)
                return
            end if
        end do
        t = s
    end function strip_comment

    function lower(s) result(t)
        !! Lower case outside character literals.
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        integer :: k, c
        character :: quote
        quote = ' '
        t = s
        do k = 1, len(s)
            if (quote /= ' ') then
                if (s(k:k) == quote) quote = ' '
                cycle
            end if
            if (s(k:k) == "'" .or. s(k:k) == '"') then
                quote = s(k:k)
                cycle
            end if
            c = iachar(s(k:k))
            if (c >= 65 .and. c <= 90) t(k:k) = achar(c + 32)
        end do
    end function lower

    subroutine statements(lines, stmts)
        !! Logical statements: lines joined at `&`, comments removed.
        type(line_t), intent(in) :: lines(:)
        type(stmt_t), allocatable, intent(out) :: stmts(:)
        type(stmt_t), allocatable :: grown(:)
        character(len=:), allocatable :: code, acc
        integer :: k, n, first
        logical :: open_stmt
        allocate (stmts(16))
        n = 0
        open_stmt = .false.
        acc = ""
        first = 0
        do k = 1, size(lines)
            code = trim(strip_comment(lines(k)%s))
            code = adjustl(code)
            if (open_stmt) then
                if (len(code) > 0) then
                    if (code(1:1) == '&') code = code(2:)
                end if
            else
                first = k
                acc = ""
            end if
            if (len_trim(code) > 0) then
                code = trim(code)
                if (code(len(code):len(code)) == '&') then
                    acc = acc // code(1:len(code) - 1)
                    open_stmt = .true.
                    cycle
                end if
            end if
            acc = acc // code
            open_stmt = .false.
            if (len_trim(acc) == 0) cycle
            if (n == size(stmts)) then
                allocate (grown(2 * n))
                grown(1:n) = stmts(1:n)
                call move_alloc(grown, stmts)
            end if
            n = n + 1
            stmts(n)%text = lower(trim(adjustl(acc)))
            stmts(n)%first = first
            stmts(n)%last = k
        end do
        allocate (grown(n))
        grown = stmts(1:n)
        call move_alloc(grown, stmts)
    end subroutine statements

    subroutine split_top(s, parts)
        !! Comma-separated items at parenthesis depth zero, trimmed.
        character(*), intent(in) :: s
        type(line_t), allocatable, intent(out) :: parts(:)
        type(line_t), allocatable :: grown(:)
        integer :: k, depth, start, n
        character :: quote
        allocate (parts(8))
        n = 0
        depth = 0
        start = 1
        quote = ' '
        do k = 1, len(s) + 1
            if (k <= len(s)) then
                if (quote /= ' ') then
                    if (s(k:k) == quote) quote = ' '
                    cycle
                end if
                select case (s(k:k))
                case ("'", '"')
                    quote = s(k:k)
                    cycle
                case ('(', '[')
                    depth = depth + 1
                    cycle
                case (')', ']')
                    depth = depth - 1
                    cycle
                case (',')
                    if (depth /= 0) cycle
                case default
                    cycle
                end select
            end if
            if (n == size(parts)) then
                allocate (grown(2 * n))
                grown(1:n) = parts(1:n)
                call move_alloc(grown, parts)
            end if
            n = n + 1
            parts(n)%s = trim(adjustl(s(start:k - 1)))
            start = k + 1
        end do
        allocate (grown(n))
        grown = parts(1:n)
        call move_alloc(grown, parts)
    end subroutine split_top

    pure logical function is_name_char(c)
        character, intent(in) :: c
        is_name_char = (c >= 'a' .and. c <= 'z') .or. (c >= 'A' .and. c <= 'Z') .or. &
            (c >= '0' .and. c <= '9') .or. c == '_'
    end function is_name_char

    pure logical function starts_word(s, word)
        !! `s` begins with the keyword `word` followed by a non-name character.
        character(*), intent(in) :: s, word
        starts_word = .false.
        if (len(s) < len(word)) return
        if (s(1:len(word)) /= word) return
        if (len(s) == len(word)) then
            starts_word = .true.
        else
            starts_word = .not. is_name_char(s(len(word) + 1:len(word) + 1))
        end if
    end function starts_word

end module fortplate_source
