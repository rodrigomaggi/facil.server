# Repository Guidelines

## Project Structure & Module Organization

This is a legacy Harbour/xHarbour business application. Most source files live in the repository root: `.prg` files implement modules, `.ch` files provide includes, and `.hbl` files contain module-specific build commands. Examples include `prestamo.prg` (loans), `caja.prg` (cash operations), and shared routines in `rutinas.prg` and `form.prg`. Root-level executables coexist with source; `obj/` holds object files. `qr/` contains a PHP QR-code utility, Composer manifests, and bundled dependencies in `qr/vendor/`. Manual test programs also live in the root.

## Build, Test, and Development Commands

- `cat caj.hbl`: inspect the cash module's build command and source dependencies before compiling.
- `hbmk2 caja.prg arqaux.prg getprn.prg browse.prg fuera.prg rutinas.prg form.prg`: build the cash module using the command recorded in `caj.hbl`; requires an installed Harbour toolchain and its dependencies.
- `cd qr && composer install`: install the PHP dependencies recorded in `composer.lock`.
- `cd qr && php qr.php`: generate the example `qr.png` using the bundled PHP utility.

There is no standard root build or automated test command. Check the relevant `.hbl` file for each executable; older build definitions also reference xHarbour and machine-specific include paths.

## Coding Style & Naming Conventions

Follow the surrounding `.prg` code: retain existing indentation, keyword capitalization, Spanish domain names, and `Procedure`/`Function` structure. Use short, descriptive lowercase filenames consistent with nearby modules. Preserve file encoding and line endings; legacy files include CRLF and mixed conventions. No repository-wide formatter or linter configuration is established. Avoid broad formatting changes and direct edits to `qr/vendor/`.

## Testing Guidelines

Programs such as `testfecha.prg`, `tests.prg`, and `testprn.prg` are manual diagnostics, not an automated test suite. No coverage threshold is configured. Add focused diagnostics using the existing `test*.prg` naming pattern when useful. Validate changed business flows against disposable data and record inputs, expected results, and observed results.

## Commit & Pull Request Guidelines

Recent commits use short Spanish summaries such as `actualizacion` and `cambios varios`. Prefer a specific summary naming the affected module and behavior. Pull requests should describe the change, affected modules, build command, and manual validation; link relevant issues and include terminal captures for visible interface changes.

## Configuration & Data Safety

Inspect runtime paths before execution: `caja.prg` defaults to `/datos` and reads `SDBF` and `SUC`. Use isolated test data for financial operations. Keep credentials and customer data out of commits, and review generated executable changes separately from source changes.
