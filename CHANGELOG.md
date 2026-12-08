# changelog

## 0.1.1.2 - 12/08/2026

- fix aarch64 memory order bug

## 0.1.1.1 - 12/06/2026

- `--cabal` finds the licenses of packages from a `source-repository-package`
  in their checkout under the build directory, instead of saying they have no
  license (and failing `--preamble`) when they aren't built yet
- `--cabal` reads unbuilt packages' `.cabal` files through the
  `01-index.tar.idx` cabal keeps next to Hackage's index, instead of reading
  the whole gigabyte tar every time. it still scans the tar when the `.idx`
  is missing or doesn't match

## 0.1.1.0 - 11/29/2026

- `--no-nested` makes `--submodules` look only at the checkout's own
  submodules, not the ones inside them
- `--skip-unlicensed` makes `--preamble` leave out packages and submodules
  without a license instead of failing, still listing them on stderr

## 0.1.0.0 - 11/27/2026

first release.

- matches files against the SPDX license list's templates, following the
  SPDX license matching guidelines and Spdx-Java-Library
- whole-file matches, licenses inside a file, and standard license headers
  in source files, with the lines they're on
- `--explain` says where a file stops matching a license
- text and json output, directories walked, binary files and files over
  10 MiB in them skipped
- license list 3.29.0 built in, `--data` for a license-list-data checkout
- `--cabal` lists the licenses of the Hackage packages a cabal project links
  into its executables, from its build plan, with `--summary` and
  `--preamble` shaped like Terra's `%cargo_license_summary_online` and
  `%cargo_license_preamble_online`. license files are checked against the
  declared licenses
- `--preamble` always gives a valid SPDX expression (LicenseRef- for
  licenses that aren't SPDX), and fails when a package has no license
- `--stack` does the same for stack projects, from `stack ls dependencies`,
  following installed libraries through the package databases
- `--submodules` lists the licenses of a git checkout's submodules, nested
  ones too, from the license files at each one's top
