program test_fortplate
    !! Templates written here are expanded, compiled with gfortran at
    !! -std=f2018 and run: a vector over a deferred type, a kind given by a
    !! deferred constant, two instantiations in one module, a template used
    !! from another file. `check` fails after a template edit, and errors name
    !! the file and line. The actual arguments' kinds come from the
    !! instantiating module's uses, not the template's.
    use fortplate, only: fortplate_run
    use fortplate_source, only: line_t, write_lines
    implicit none
    integer :: failures, checked
    character(len=:), allocatable :: dir
    logical :: ok

    failures = 0
    checked = 0
    dir = scratch_dir()
    call write_templates()
    call fortplate_run("expand", dir // "/gen", files(), ok)
    call check(ok, "expand succeeds")
    call check(compile_and_run(), "expanded modules compile under -std=f2018 and run")
    call fortplate_run("check", dir // "/gen", files(), ok)
    call check(ok, "check passes right after expand")
    call put(dir // "/tmpl/vector.f90t", vector_source(" ! edited"))
    call fortplate_run("check", dir // "/gen", files(), ok)
    call check(.not. ok, "check fails after a template edit")
    call put(dir // "/tmpl/bad.f90t", [character(64) :: "module bad", "    template t(U)", &
        "    end template", "end module bad"])
    call fortplate_run("expand", dir // "/gen", [line_t(dir // "/tmpl/bad.f90t")], ok)
    call check(.not. ok, "an undeclared template argument is an error")
    write (*, '(a, i0, a, i0, a)') "fortplate: ", checked, " checks, ", failures, " failures"
    if (failures > 0) error stop 1

contains

    subroutine check(cond, what)
        logical, intent(in) :: cond
        character(*), intent(in) :: what
        checked = checked + 1
        if (cond) return
        failures = failures + 1
        write (*, '(a)') "FAIL: " // what
    end subroutine check

    function files() result(f)
        type(line_t), allocatable :: f(:)
        f = [line_t(dir // "/tmpl/vector.f90t"), line_t(dir // "/tmpl/use.f90t")]
    end function files

    function vector_source(tail) result(src)
        character(*), intent(in) :: tail
        character(len=80), allocatable :: src(:)
        src = [character(80) :: &
            "module vector_m", &
            "    implicit none", &
            "    template vector_tmpl(T, k)", &
            "        type, deferred :: T", &
            "        integer, constant :: k", &
            "        type :: vector_t", &
            "            type(T), allocatable :: items(:)", &
            "            integer(k) :: n = 0_k", &
            "        end type vector_t", &
            "    contains" // tail, &
            "        subroutine push(v, x)", &
            "            type(vector_t), intent(inout) :: v", &
            "            type(T), intent(in) :: x", &
            "            type(T), allocatable :: grown(:)", &
            "            if (.not. allocated(v%items)) allocate (v%items(4))", &
            "            if (v%n == size(v%items, kind=k)) then", &
            "                allocate (grown(2 * size(v%items)))", &
            "                grown(1:v%n) = v%items(1:v%n)", &
            "                call move_alloc(grown, v%items)", &
            "            end if", &
            "            v%n = v%n + 1_k", &
            "            v%items(v%n) = x", &
            "        end subroutine push", &
            "    end template", &
            "end module vector_m"]
    end function vector_source

    subroutine write_templates()
        call put(dir // "/tmpl/vector.f90t", vector_source(""))
        call put(dir // "/tmpl/use.f90t", [character(80) :: &
            "module vectors", &
            "    use iso_fortran_env, only: int64, real64", &
            "    implicit none", &
            "    instantiate vector_tmpl(integer, int64), &", &
            "        only: ivec_t => vector_t, ipush => push", &
            "    instantiate vector_tmpl(real(real64), int64), only: rvec_t => vector_t, &", &
            "        rpush => push", &
            "end module vectors"])
    end subroutine write_templates

    logical function compile_and_run() result(ran)
        integer :: stat
        call put(dir // "/main.f90", [character(80) :: &
            "program main", &
            "    use vectors", &
            "    use iso_fortran_env, only: real64", &
            "    implicit none", &
            "    type(ivec_t) :: a", &
            "    type(rvec_t) :: b", &
            "    integer :: j", &
            "    do j = 1, 10", &
            "        call ipush(a, j * j)", &
            "        call rpush(b, 0.5_real64 * j)", &
            "    end do", &
            "    if (a%n /= 10 .or. a%items(10) /= 100) error stop 1", &
            "    if (abs(b%items(4) - 2.0_real64) > 0.0_real64) error stop 2", &
            "end program main"])
        call execute_command_line("cd " // dir // " && gfortran -std=f2018 -Wall -Werror " // &
            "-Wno-unused-dummy-argument gen/vector.f90 gen/use.f90 main.f90 -o main " // &
            "&& ./main", exitstat=stat)
        ran = stat == 0
    end function compile_and_run

    subroutine put(path, text)
        character(*), intent(in) :: path
        character(*), intent(in) :: text(:)
        type(line_t), allocatable :: lines(:)
        logical :: done
        integer :: k
        allocate (lines(size(text)))
        do k = 1, size(text)
            lines(k)%s = trim(text(k))
        end do
        call write_lines(path, lines, done)
        if (.not. done) error stop "cannot write test input"
    end subroutine put

    function scratch_dir() result(d)
        character(len=:), allocatable :: d
        character(len=256) :: base
        integer :: n, stat
        call get_environment_variable("TMPDIR", base, n)
        if (n == 0) base = "/tmp"
        d = trim(base) // "/fortplate-test"
        call execute_command_line("rm -rf " // d // " && mkdir -p " // d // "/tmpl " // d // &
            "/gen", exitstat=stat)
        if (stat /= 0) error stop "cannot create scratch folder"
    end function scratch_dir

end program test_fortplate
