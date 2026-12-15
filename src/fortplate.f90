module fortplate
    !! Expansion of Fortran 2028 templates (J3/26-007, clause 16) into Fortran
    !! 2018 modules. A template is a `template name(args) ... end template`
    !! block inside a module, with deferred types (`type, deferred :: T`) and
    !! deferred constants (`integer, constant :: k`). An `instantiate name(actuals),
    !! only: local => remote` statement in a module becomes a generated module
    !! with the arguments substituted and a `use` of it.
    use fortplate_source, only: line_t, stmt_t, read_lines, write_lines, statements, lower, &
        split_top, is_name_char, starts_word
    implicit none
    private

    public :: fortplate_run, expand_files

    type :: template_t
        character(len=:), allocatable :: name, file, host
        type(line_t), allocatable :: args(:), body(:), uses(:)
        logical, allocatable :: is_type(:)
        integer :: line = 0
    end type template_t

    type :: pending_t
        !! Generated modules to place before a module line, uses after it.
        type(line_t), allocatable :: gen(:), uses(:)
    end type pending_t

    type :: unit_t
        !! One input file and its expansion.
        character(len=:), allocatable :: path
        type(line_t), allocatable :: lines(:), out(:)
        type(stmt_t), allocatable :: stmts(:)
    end type unit_t

    character(*), parameter :: INTRINSIC(6) = [character(16) :: "integer", "real", "complex", &
        "logical", "character", "double"]

contains

    subroutine fortplate_run(mode, out_dir, files, ok)
        !! `mode` "expand" writes `out_dir/<name>.f90` for every `<name>.f90t`,
        !! "check" fails where such a file is missing or differs.
        character(*), intent(in) :: mode, out_dir
        type(line_t), intent(in) :: files(:)
        logical, intent(out) :: ok
        type(unit_t), allocatable :: units(:)
        type(line_t), allocatable :: have(:)
        character(len=:), allocatable :: target
        logical :: done, same
        integer :: k
        call expand_files(files, units, ok)
        if (.not. ok) return
        do k = 1, size(units)
            target = out_dir // "/" // base_name(units(k)%path) // ".f90"
            if (mode == "check") then
                call read_lines(target, have, done)
                same = done
                if (same) same = equal(have, units(k)%out)
                if (.not. same) then
                    write (0, '(a)') "fortplate: " // target // " is out of date; run fortplate expand"
                    ok = .false.
                end if
            else
                call write_lines(target, units(k)%out, done)
                if (.not. done) then
                    write (0, '(a)') "fortplate: cannot write " // target
                    ok = .false.
                end if
            end if
        end do
    end subroutine fortplate_run

    subroutine expand_files(files, units, ok)
        !! Templates from every file, then each file with its instantiations.
        type(line_t), intent(in) :: files(:)
        type(unit_t), allocatable, intent(out) :: units(:)
        logical, intent(out) :: ok
        type(template_t), allocatable :: templates(:)
        integer :: k
        logical :: read_ok
        allocate (units(size(files)), templates(0))
        ok = .true.
        do k = 1, size(files)
            units(k)%path = files(k)%s
            call read_lines(files(k)%s, units(k)%lines, read_ok)
            if (.not. read_ok) then
                write (0, '(a)') "fortplate: cannot read " // files(k)%s
                ok = .false.
                return
            end if
            call statements(units(k)%lines, units(k)%stmts)
            call collect_templates(units(k), templates, ok)
        end do
        if (.not. ok) return
        do k = 1, size(units)
            call expand_unit(units(k), templates, ok)
        end do
    end subroutine expand_files

    subroutine collect_templates(u, templates, ok)
        type(unit_t), intent(in) :: u
        type(template_t), allocatable, intent(inout) :: templates(:)
        logical, intent(inout) :: ok
        type(template_t) :: t
        type(line_t), allocatable :: uses(:)
        character(len=:), allocatable :: host
        integer :: k, j, endk
        host = ""
        allocate (uses(0))
        k = 0
        do while (k < size(u%stmts))
            k = k + 1
            associate (s => u%stmts(k)%text)
                if (is_module(s)) then
                    host = trim(adjustl(s(7:)))
                    deallocate (uses)
                    allocate (uses(0))
                else if (starts_word(s, "use")) then
                    do j = u%stmts(k)%first, u%stmts(k)%last
                        call push(uses, u%lines(j)%s)
                    end do
                else if (is_template_header(s)) then
                    call parse_template(u, k, host, uses, t, endk, ok)
                    if (.not. ok) return
                    call add_template(templates, t)
                    k = endk
                end if
            end associate
        end do
    end subroutine collect_templates

    subroutine parse_template(u, k, host, uses, t, endk, ok)
        !! The template whose header is statement `k`, up to its end statement.
        type(unit_t), intent(in) :: u
        integer, intent(in) :: k
        character(*), intent(in) :: host
        type(line_t), intent(in) :: uses(:)
        type(template_t), intent(out) :: t
        integer, intent(out) :: endk
        logical, intent(inout) :: ok
        type(line_t), allocatable :: names(:)
        logical, allocatable :: declared(:), skip(:)
        character(len=:), allocatable :: s, attrs
        integer :: j, a, p, q, line
        s = u%stmts(k)%text
        p = index(s, "(")
        q = index(s, ")", back=.true.)
        t%name = trim(adjustl(s(9:p - 1)))
        t%file = u%path
        t%host = host
        t%line = u%stmts(k)%first
        allocate (t%uses(size(uses)))
        t%uses = uses
        call split_top(s(p + 1:q - 1), t%args)
        allocate (t%is_type(size(t%args)), declared(size(t%args)))
        declared = .false.
        t%is_type = .false.
        allocate (skip(size(u%lines)))
        skip = .false.
        endk = 0
        do j = k + 1, size(u%stmts)
            s = u%stmts(j)%text
            if (s == "end template" .or. s == "endtemplate" .or. &
                starts_word(s, "end template") .or. starts_word(s, "endtemplate")) then
                endk = j
                exit
            end if
            p = index(s, "::")
            if (p == 0) cycle
            attrs = s(1:p - 1)
            if (index(attrs, "deferred") == 0 .and. index(attrs, "constant") == 0) cycle
            call split_top(s(p + 2:), names)
            do a = 1, size(names)
                q = find(t%args, names(a)%s)
                if (q == 0) then
                    call fail(u%path, u%stmts(j)%first, "'" // names(a)%s // &
                        "' is not an argument of template " // t%name, ok)
                    return
                end if
                declared(q) = .true.
                t%is_type(q) = index(attrs, "deferred") > 0
            end do
            skip(u%stmts(j)%first:u%stmts(j)%last) = .true.
        end do
        if (endk == 0) then
            call fail(u%path, t%line, "template " // t%name // " has no end template", ok)
            return
        end if
        do a = 1, size(t%args)
            if (.not. declared(a)) then
                call fail(u%path, t%line, "argument '" // t%args(a)%s // "' of template " // &
                    t%name // " is not declared", ok)
                return
            end if
        end do
        allocate (t%body(0))
        do line = u%stmts(k)%last + 1, u%stmts(endk)%first - 1
            if (.not. skip(line)) call push(t%body, u%lines(line)%s)
        end do
    end subroutine parse_template

    subroutine expand_unit(u, templates, ok)
        !! The file without template blocks, each instantiation as a generated
        !! module before its host module and a use statement inside it.
        type(unit_t), intent(inout) :: u
        type(template_t), intent(in) :: templates(:)
        logical, intent(inout) :: ok
        type(pending_t), allocatable :: pend(:)
        type(line_t), allocatable :: host_uses(:)
        logical, allocatable :: drop(:)
        character(len=:), allocatable :: s, host
        integer :: k, j, count, line, module_line
        allocate (drop(size(u%lines)), pend(size(u%lines)), u%out(0))
        do line = 1, size(u%lines)
            allocate (pend(line)%gen(0), pend(line)%uses(0))
        end do
        drop = .false.
        call push(u%out, "! Generated by fortplate from " // base_name(u%path) // &
            ".f90t. Do not edit.")
        host = ""
        count = 0
        module_line = 0
        allocate (host_uses(0))
        k = 0
        do while (k < size(u%stmts))
            k = k + 1
            s = u%stmts(k)%text
            if (is_module(s)) then
                host = trim(adjustl(s(7:)))
                module_line = u%stmts(k)%first
                count = 0
                deallocate (host_uses)
                allocate (host_uses(0))
            else if (starts_word(s, "use")) then
                do j = u%stmts(k)%first, u%stmts(k)%last
                    call push(host_uses, u%lines(j)%s)
                end do
            else if (is_template_header(s)) then
                do j = k + 1, size(u%stmts)
                    if (starts_word(u%stmts(j)%text, "end template") .or. &
                        starts_word(u%stmts(j)%text, "endtemplate")) exit
                end do
                drop(u%stmts(k)%first:u%stmts(min(j, size(u%stmts)))%last) = .true.
                k = j
            else if (starts_word(s, "instantiate")) then
                if (module_line == 0) then
                    call fail(u%path, u%stmts(k)%first, "instantiate outside a module", ok)
                    return
                end if
                count = count + 1
                call instantiate(u, k, host, host_uses, count, templates, &
                    pend(module_line)%gen, pend(module_line)%uses, ok)
                if (.not. ok) return
                drop(u%stmts(k)%first:u%stmts(k)%last) = .true.
            end if
        end do
        do line = 1, size(u%lines)
            do j = 1, size(pend(line)%gen)
                call push(u%out, pend(line)%gen(j)%s)
            end do
            if (.not. drop(line)) call push(u%out, u%lines(line)%s)
            do j = 1, size(pend(line)%uses)
                call push(u%out, pend(line)%uses(j)%s)
            end do
        end do
    end subroutine expand_unit

    subroutine instantiate(u, k, host, host_uses, count, templates, gen, uses, ok)
        !! The module for instantiate statement `k` and the use statement of it.
        !! It uses what the template's module uses and what the instantiating
        !! module uses before the statement, where the actual arguments' names
        !! come from.
        type(unit_t), intent(in) :: u
        integer, intent(in) :: k, count
        character(*), intent(in) :: host
        type(line_t), intent(in) :: host_uses(:)
        type(template_t), intent(in) :: templates(:)
        type(line_t), allocatable, intent(inout) :: gen(:), uses(:)
        logical, intent(inout) :: ok
        type(line_t), allocatable :: actuals(:)
        character(len=:), allocatable :: s, raw, name, modname, only
        integer :: p, q, t, j, depth, line
        s = u%stmts(k)%text
        raw = keep_case(u, k)
        p = index(s, "(")
        name = trim(adjustl(s(12:p - 1)))
        depth = 0
        q = 0
        do j = p, len(s)
            if (s(j:j) == "(") depth = depth + 1
            if (s(j:j) == ")") depth = depth - 1
            if (depth == 0) then
                q = j
                exit
            end if
        end do
        call split_top(raw(p + 1:q - 1), actuals)
        only = ""
        j = index(s(q:), "only")
        if (j > 0) then
            j = q + j - 1
            only = trim(adjustl(raw(index(raw(j:), ":") + j:)))
        end if
        t = 0
        do j = 1, size(templates)
            if (templates(j)%name == name) t = j
        end do
        line = u%stmts(k)%first
        if (t == 0) then
            call fail(u%path, line, "no template named " // name, ok)
            return
        end if
        if (size(actuals) /= size(templates(t)%args)) then
            call fail(u%path, line, "template " // name // " takes " // &
                itoa(size(templates(t)%args)) // " arguments", ok)
            return
        end if
        modname = host // "_" // name // "_" // itoa(count)
        call push(gen, "module " // modname)
        call push(gen, "    !! fortplate: " // name // "(" // join(actuals) // ") from " // &
            base_name(templates(t)%file) // ".f90t")
        do j = 1, size(templates(t)%uses)
            call push(gen, templates(t)%uses(j)%s)
        end do
        do j = 1, size(host_uses)
            call push(gen, host_uses(j)%s)
        end do
        call push(gen, "    implicit none")
        do j = 1, size(templates(t)%body)
            call push(gen, substitute(templates(t)%body(j)%s, templates(t), actuals))
        end do
        call push(gen, "end module " // modname)
        call push(gen, "")
        if (len(only) > 0) then
            call push(uses, "    use " // modname // ", only: " // only)
        else
            call push(uses, "    use " // modname)
        end if
    end subroutine instantiate

    function substitute(line, t, actuals) result(out)
        !! The line with deferred names replaced; `type(T)` of an intrinsic
        !! actual becomes the actual type itself.
        character(*), intent(in) :: line
        type(template_t), intent(in) :: t
        type(line_t), intent(in) :: actuals(:)
        character(len=:), allocatable :: out, word
        integer :: k, e, a, p, q
        character :: quote
        out = ""
        k = 1
        quote = ' '
        do while (k <= len(line))
            if (quote /= ' ') then
                if (line(k:k) == quote) quote = ' '
                out = out // line(k:k)
                k = k + 1
                cycle
            end if
            if (line(k:k) == "'" .or. line(k:k) == '"') then
                quote = line(k:k)
                out = out // line(k:k)
                k = k + 1
                cycle
            end if
            if (line(k:k) == "!") then
                out = out // line(k:)
                return
            end if
            if (.not. is_name_char(line(k:k))) then
                out = out // line(k:k)
                k = k + 1
                cycle
            end if
            e = k
            do while (e < len(line))
                if (.not. is_name_char(line(e + 1:e + 1))) exit
                e = e + 1
            end do
            word = lower(line(k:e))
            if (word == "type") then
                ! type ( T ) with an intrinsic actual for T
                p = skip_blanks(line, e + 1)
                if (p <= len(line)) then
                    if (line(p:p) == "(") then
                        q = index(line(p:), ")") + p - 1
                        if (q > p) then
                            a = find(t%args, trim(adjustl(lower(line(p + 1:q - 1)))))
                            if (a > 0) then
                                if (t%is_type(a) .and. is_intrinsic(actuals(a)%s)) then
                                    out = out // actuals(a)%s
                                    k = q + 1
                                    cycle
                                end if
                            end if
                        end if
                    end if
                end if
            end if
            a = find(t%args, word)
            if (a > 0) then
                out = out // actuals(a)%s
            else if (is_digit(word(1:1)) .and. index(word, "_") > 0) then
                ! kind parameter of a literal, 1.0_k
                p = index(word, "_")
                a = find(t%args, word(p + 1:))
                if (a > 0) then
                    out = out // line(k:k + p - 1) // actuals(a)%s
                else
                    out = out // line(k:e)
                end if
            else
                out = out // line(k:e)
            end if
            k = e + 1
        end do
    end function substitute

    pure logical function is_digit(c)
        character, intent(in) :: c
        is_digit = c >= '0' .and. c <= '9'
    end function is_digit

    pure integer function skip_blanks(s, k) result(p)
        character(*), intent(in) :: s
        integer, intent(in) :: k
        p = k
        do while (p <= len(s))
            if (s(p:p) /= " ") exit
            p = p + 1
        end do
    end function skip_blanks

    logical function is_intrinsic(actual)
        character(*), intent(in) :: actual
        integer :: j
        is_intrinsic = .false.
        do j = 1, size(INTRINSIC)
            if (starts_word(lower(trim(adjustl(actual))), trim(INTRINSIC(j)))) is_intrinsic = .true.
        end do
    end function is_intrinsic

    function keep_case(u, k) result(raw)
        !! The joined statement as written: same rules as `statements`.
        type(unit_t), intent(in) :: u
        integer, intent(in) :: k
        character(len=:), allocatable :: raw, code
        integer :: j, c
        raw = ""
        do j = u%stmts(k)%first, u%stmts(k)%last
            code = trim(adjustl(strip_comment_raw(u%lines(j)%s)))
            if (len(code) > 0) then
                if (code(1:1) == "&" .and. j > u%stmts(k)%first) code = code(2:)
            end if
            c = len_trim(code)
            if (c > 0) then
                if (code(c:c) == "&") code = code(1:c - 1)
            end if
            raw = raw // code
        end do
        raw = trim(adjustl(raw))
    end function keep_case

    function strip_comment_raw(s) result(t)
        use fortplate_source, only: strip_comment
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        t = strip_comment(s)
    end function strip_comment_raw

    logical function is_module(s)
        character(*), intent(in) :: s
        is_module = starts_word(s, "module") .and. .not. starts_word(s, "module procedure") &
            .and. .not. starts_word(s, "module function") .and. &
            .not. starts_word(s, "module subroutine")
    end function is_module

    logical function is_template_header(s)
        character(*), intent(in) :: s
        is_template_header = starts_word(s, "template") .and. index(s, "(") > 0
    end function is_template_header

    integer function find(list, name) result(k)
        type(line_t), intent(in) :: list(:)
        character(*), intent(in) :: name
        do k = 1, size(list)
            if (lower(list(k)%s) == lower(name)) return
        end do
        k = 0
    end function find

    function join(list) result(s)
        type(line_t), intent(in) :: list(:)
        character(len=:), allocatable :: s
        integer :: k
        s = ""
        do k = 1, size(list)
            if (k > 1) s = s // ", "
            s = s // list(k)%s
        end do
    end function join

    logical function equal(a, b)
        type(line_t), intent(in) :: a(:), b(:)
        integer :: k
        equal = size(a) == size(b)
        if (.not. equal) return
        do k = 1, size(a)
            if (a(k)%s /= b(k)%s) then
                equal = .false.
                return
            end if
        end do
    end function equal

    function base_name(path) result(name)
        !! File name without folders and without its last extension.
        character(*), intent(in) :: path
        character(len=:), allocatable :: name
        integer :: slash, dot
        slash = index(path, "/", back=.true.)
        name = path(slash + 1:)
        dot = index(name, ".", back=.true.)
        if (dot > 1) name = name(1:dot - 1)
    end function base_name

    function itoa(i) result(s)
        integer, intent(in) :: i
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write (buf, '(i0)') i
        s = trim(buf)
    end function itoa

    subroutine push(list, s)
        !! Append one line.
        type(line_t), allocatable, intent(inout) :: list(:)
        character(*), intent(in) :: s
        type(line_t), allocatable :: grown(:)
        integer :: n
        if (.not. allocated(list)) allocate (list(0))
        n = size(list)
        allocate (grown(n + 1))
        grown(1:n) = list
        grown(n + 1)%s = s
        call move_alloc(grown, list)
    end subroutine push

    subroutine add_template(list, t)
        type(template_t), allocatable, intent(inout) :: list(:)
        type(template_t), intent(in) :: t
        type(template_t), allocatable :: grown(:)
        integer :: n
        n = size(list)
        allocate (grown(n + 1))
        grown(1:n) = list
        grown(n + 1) = t
        call move_alloc(grown, list)
    end subroutine add_template

    subroutine fail(path, line, message, ok)
        character(*), intent(in) :: path, message
        integer, intent(in) :: line
        logical, intent(inout) :: ok
        write (0, '(a)') path // ":" // itoa(line) // ": " // message
        ok = .false.
    end subroutine fail

end module fortplate
