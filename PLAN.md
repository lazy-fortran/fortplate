# fortplate delivery plan

fortplate has no dependencies and builds with gfortran and LFortran. Tests
expand templates generated in the test, compile the output with both compilers
and run it. Every milestone keeps `fortplate check` usable in CI and in `fo`.

## P1: types and procedures

- [x] Tokenizer for free-form source: strings, comments, continuation lines,
      `!` and `&` inside strings.
- [x] `template name(args) ... end template` with `type, deferred :: T` and
      deferred constants (`integer, constant :: k`), so one template covers
      every kind.
- [x] `instantiate name(actuals), only: local => remote, ...` at module scope,
      one generated module per instantiation, names suffixed where `only:`
      gives none.
- [x] `expand` and `check` with exact error positions in the `.f90t` file.

Acceptance: fortstd's vector and hash map templates expand to modules that
gfortran 16 and LFortran compile without warnings at `-std=f2018`, and `check`
fails after a template edit until `expand` runs again.

## P2: deferred procedures and templated procedures

- [ ] Deferred procedures declared by interface inside a template, for hash
      and comparison functions.
- [ ] `requirement` blocks and `requires` statements, expanded by substitution.
- [ ] Templated procedures (`template function f(T)`) instantiated explicitly.

Acceptance: a sort template instantiated with a user type and its comparison
function sorts as the hand-written version does.

## P3: users outside fortstd

- [ ] fpm and CMake examples. `fo` runs `fortplate check` where a project has a
      `template/` directory.

Acceptance: a project outside lazy-fortran adds one template and builds with
plain fpm.

## Not planned: traits

[Traits](https://github.com/difference-scheme/Traits-for-Fortran) create a version of a procedure at its call, from the types of
the arguments. fortplate replaces names and knows no types, so this belongs to a compiler. They are not part of the
Fortran 2028 draft. Requirements (P2) say what a type has to offer and are part of it.

## Open

- Whether LFortran's own template support can compile the `.f90t` files
  directly as a second check.
