# tavro

tells which [SPDX](https://spdx.org/licenses/) licenses a file is, or has in
it, by its text. "тавро" is Ukrainian for a brand, as in the mark burned into
livestock to say whose it is.

```sh
tavro LICENSE                     # LICENSE: MIT
tavro COPYING src/                # files and whole directories
tavro --json LICENSE              # for scripts
tavro -i COPYING                  # also licenses inside one, like an exception after a GPL
tavro --explain MIT LICENSE       # where LICENSE stops being MIT
cat LICENSE | tavro               # stdin
```

```
COPYING: GPL-2.0-only, GPL-2.0-or-later
vendor/LICENSE: MIT (lines 6-22), Apache-2.0 (lines 168-368), BSD-2-Clause (lines 685-705)
src/main.c: Apache-2.0 (header, lines 2-14)
README.md: NOASSERTION
```

the exit status is 0 when every file matched something, 1 when one didn't,
and 2 when one couldn't be read or the arguments were wrong.

from a checkout, `cabal run tavro -- <args>` and `cabal test`.

## Hackage packages

`--cabal` does for a Haskell project what Terra's `%cargo_license_online`
macros do for Rust: it lists the licenses of every Hackage package linked
into the project's executables.

```sh
cabal build --dry-run             # or a real build. tavro reads the plan it writes
tavro --cabal                     # BSD-3-Clause: aeson-2.3.3.0, one line per package
tavro --cabal --summary           # each license once: # BSD-3-Clause
tavro --cabal --preamble          # BSD-2-Clause AND BSD-3-Clause AND ISC AND MIT, for License:
tavro --cabal -c exe:foo          # one component instead of every executable
tavro --cabal --json              # declared license, license files and notes per package
```

the packages come from the build plan in `dist-newstyle/cache/plan.json`,
following library dependencies only: build tools, setup scripts and test
suites aren't linked in, so they're left out, like cargo's `--edges
no-build,no-dev`. ghc's boot packages, `base` and `rts` and the rest, are
in.

each package's license is what it declares, from the cabal store's package
database, ghc's own for the boot packages, or Hackage's index for packages
the plan has that aren't built yet. Cabal's old names like `BSD3` become
SPDX ids the way Cabal converts them. then tavro reads the license files
the package installed, and says on stderr when they disagree:

```
tavro: bifunctors-5.6.3: declares BSD-3-Clause, but LICENSE reads as BSD-2-Clause
```

when a package declares something that isn't SPDX, like `OtherLicense`, its
license file's text is used instead. text can't tell `MIT OR Apache-2.0`
from `MIT AND Apache-2.0`, or `GPL-2.0-only` from `GPL-2.0-or-later`, so
tavro doesn't guess at those and leaves the declared license with a note.

### stack

`--stack` does the same for a stack project, with `--summary`, `--preamble`
and `--json` as above:

```sh
tavro --stack                     # BSD-3-Clause: aeson-2.3.3.0
tavro --stack --summary
tavro --stack --test              # the project's test suites count too
tavro --stack --stack-option=--system-ghc
```

the project's packages and their direct dependencies come from `stack ls
dependencies json`. below that, stack's graph lists what every component
of a package needs, test suites included, so vector would bring in tasty.
the package databases only list what a library links against, so tavro
follows installed packages through those, and uses stack's graph only for
what isn't built yet. stack's license field turns SPDX back into Cabal's
old names, and `GPL-3.0-or-later AND CC-BY-3.0` into
`GPL30orlaterANDCCBY30`, so licenses come from the package databases and
the Hackage index here too. stack lists packages, not components, so
`--component` is cabal only.

## git submodules

`--submodules` lists the licenses of a git checkout's submodules, nested
ones included, for packages that bundle their submodules as extra sources.
each submodule's license comes from the license files at its top, and the
files in a [REUSE](https://reuse.software) `LICENSES/` directory there.
`--summary`, `--preamble` and `--json` work as they do for `--cabal`.

```sh
git submodule update --init --recursive
tavro --submodules                # MIT: vendor/foo, one line per submodule
tavro --submodules --preamble     # Apache-2.0 AND ISC AND MIT, for License:
```

the submodules need to be checked out. ones that aren't are left out, with
a note on stderr. there's no declared license to go by, so a submodule with
`LICENSE-MIT` and `LICENSE-APACHE` comes out as `Apache-2.0 AND MIT`, with a
note that a dual-licensed project means `OR`. a submodule with no license
file, or one whose text reads the same as more than one license, is
`NOASSERTION`.

### rpm macros

`rpm/macros.tavro` has `%cabal_license_online`,
`%cabal_license_summary_online` and `%cabal_license_preamble_online`,
which run these after `%build`, with `-c` for a component, and
`%stack_license_online`, `%stack_license_summary_online` and
`%stack_license_preamble_online` for stack projects.

## how it matches

matching follows the SPDX
[license matching guidelines](https://spdx.github.io/spdx-spec/v2.3/license-matching-guidelines-and-templates/),
the way [Spdx-Java-Library](https://github.com/spdx/Spdx-Java-Library)
implements them. each license's template from the license list is compiled
into a matcher, and text matches when it's the template's text give or take
what the guidelines allow:

- case, whitespace, and the kind of quotes and dashes (B.4–B.6)
- comment markers at the start and end of lines, and separator lines like
  `-----` (B.7)
- varietal spellings, `licence`/`license`, `copyright owner`/`copyright
  holder` and the rest of
  [equivalentwords.txt](https://spdx.org/licenses/equivalentwords.txt) (B.9)
- `©`, `(c)` and `Copyright` (B.10), `http://` and `https://` (B.14)
- the template's `<<var>>` parts, like the copyright line, which match their
  regex, and `<<beginOptional>>` parts, like the title, which can be left out

a file matches as a whole (`MIT`), or when it doesn't, tavro looks for
licenses inside it (`MIT (lines 6-22)`) and for the standard license headers
that go in source files (`Apache-2.0 (header, lines 2-14)`). `-w` only
reports whole matches, and `-i` looks inside even when the whole file
matched.

the license list is compiled in. `--data` takes a
[license-list-data](https://github.com/spdx/license-list-data) checkout
instead, to match against a newer list without rebuilding, and
`scripts/fetch-license-data.sh [TAG]` updates the copy in `data/`.

### differences from Spdx-Java-Library

- the Java matcher walks the template greedily: each var and optional
  commits to the first place the next 15 words of text line up. tavro
  compiles the template to a small program and searches every way through
  it, with a visited set so nothing is tried twice, so a var whose next
  words also appear inside it can't send it down the wrong path
- some templates put an optional in the middle of a word
  (`license<<beginOptional>>s<<endOptional>>`) or leave out a space next to
  one (NTP-0's `name<<beginOptional>>s<<endOptional>>of`). Java handles
  the first case for one-word optionals at the end of a text piece. tavro
  tries both joinings for any short optional touching a word
- separator runs like `=====` are dropped wherever they are, not just at the
  end of a line, so a title underline inside an optional doesn't turn into a
  stray dash
- a literal `^L` page break, as some old copies of the GPL have, is ignored
- standard license headers are matched too
- matches inside a larger text start at the copyright line nearest the
  license, not the first `Copyright` anywhere above it

every license's reference text in the license list matches its own
template, which is what the test suite checks.

### what doesn't match

matching is strict on purpose: two texts that differ in words are different
licenses. some real copies differ from the license list's template in ways
the templates don't allow yet, mostly the Free Software Foundation's
address. a GPL or LGPL with the old `59 Temple Place` address, or with
`<https://fsf.org/>` in place of it, is NOASSERTION here, and is in
Spdx-Java-Library too. `--explain` shows where a file and a license part
ways:

```
$ tavro --explain LGPL-2.1-only COPYING
COPYING: doesn't match LGPL-2.1-only, it's missing words the license needs: 02110-1301, 51, fifth, floor, franklin, street
```

those are fixed upstream, in
[license-list-XML](https://github.com/spdx/license-list-XML).

## license

GPL-3.0-or-later. the SPDX license list in `data/`, which is compiled into
the binary, is from [license-list-data](https://github.com/spdx/license-list-data)
under CC-BY-3.0, in `data/LICENSE`.
