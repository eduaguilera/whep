# CRAN submission comments for whep 0.4.0

## This is an update, not a new submission

whep 0.1.0, 0.2.0, 0.3.0, and 0.3.1 are already on CRAN, so 0.4.0 is the fifth
release. The package name, maintainer, and license are unchanged.

## What changed since 0.3.1

`NEWS.md` carries the full per-change list. In summary, 0.4.0 expands the
package: the namespace grows to 391 exported functions (plus 47 S3 methods).
The new entry points cover gridded soil carbon, soil nitrogen, and water
balances, the FABIO-style footprint and its stressor extensions, and the polity
crosswalk that resolves historical territories.

Several changes move published numbers; each is described in `NEWS.md` with its
before/after magnitude. Every example runs during `R CMD check`: the package
uses no `\dontrun{}` and no `\donttest{}`.

## Test environments

* local: Ubuntu 24.04.5 LTS, R 4.5.2 (`R CMD check --as-cran`)
* GitHub Actions (`.github/workflows/R-CMD-check.yaml`):
  * ubuntu-latest, R-release (every PR and push)
  * ubuntu-latest, R-oldrel-1 (every PR and push)
  * macos-latest, R-release (every PR and push)
  * windows-latest, R-release (every PR and push)
  * ubuntu-latest, R-devel (weekly schedule and manual dispatch)
* win-builder, R-release and R-devel (TO RUN, see checklist below)
* R-hub (TO RUN, see checklist below)

## R CMD check results

TO FILL IN at submission, from the run in step 2 of the checklist below.
Nothing in this section has been measured on the release version yet, because
`DESCRIPTION` has not been bumped from `0.3.0.9000` to `0.4.0`.

## Possible NOTEs, and why they are expected

* **Size of tarball (currently 17.68 MB built with vignettes, 17.56 MB without;
  exceeds the 5 MB CRAN ceiling).** `data/polities.rda` accounts for 10.24 MB
  (`xz`-compressed) of the tarball; `R/` (2.68 MB compressed), `tests/`
  (2.20 MB compressed), `man/` (1.00 MB compressed), and the remaining `data/`
  files (1.39 MB compressed) account for the rest. See step 9 in the maintainer
  checklist: decide before submission whether to move `polities` out of `data/`
  or request a size exception (0.3.1 on CRAN was 0.84 MB).
* **`Imports` includes 24 non-default packages.** The package spans several
  independent pipelines (FAOSTAT ingestion, Parquet and NetCDF I/O, sparse
  linear algebra, ODE integration, and spatial aggregation). Every import is
  called unconditionally by exported code, so moving one to `Suggests` would
  leave that entry point unusable rather than degraded.
* **HTTP 403 responses from automated URL checks.** Local `R CMD check
  --as-cran` and `urlchecker::url_check()` receive HTTP 403 bot challenges from
  several official provider domains:
  * IBGE SIDRA API (`https://apisidra.ibge.gov.br`) and IBGE aggregates API
    docs (`https://servicodados.ibge.gov.br/api/docs/agregados?versao=3`),
    verified via Internet Archive and manual fetch (whep#1603).
  * USDA ERS (`https://www.ers.usda.gov/data-products/fruit-and-tree-nuts-data`)
    and USDA NASS (`https://www.nass.usda.gov/datasets/`).
  * Author ORCID links (`https://orcid.org/...`) and the package R-universe
    page (`https://eduaguilera.r-universe.dev/whep`).
  Zero 404 errors and zero invalid DOIs remain. The Ciqual home page
  (`https://ciqual.anses.fr/`, whep#1626) returned HTTP 200 on 2026-12-25.

## Reverse dependencies

whep has no reverse dependencies on CRAN. Checked with:

``` r
tools::package_dependencies(
  "whep",
  db = tools::CRAN_package_db(),
  reverse = TRUE,
  which = c("Depends", "Imports", "LinkingTo", "Suggests", "Enhances")
)
#> $whep
#> character(0)
```

So `revdepcheck::revdep_check()` has nothing to check and no downstream package
can be broken by this update.

<!--
MAINTAINER CHECKLIST (this file is .Rbuildignore'd and never ships). Run every
item immediately before submitting, replace the "TO RUN" / "TO FILL IN" markers
above with what you actually see, then delete this comment block.

1. Bump `DESCRIPTION` Version from `0.3.0.9000` to `0.4.0` and assemble the
   `# whep 0.4.0` section in `NEWS.md`. Until then `--as-cran` warns
   "Insufficient package version (submitted: 0.3.0.9000, existing: 0.3.1)" and
   "Version contains large components (0.3.0.9000)".
2. Run `R CMD build --no-manual --compact-vignettes=gs+qpdf .` followed by
   `R CMD check --as-cran --no-manual whep_0.4.0.tar.gz`, and record the exact
   counts in "R CMD check results" above.
   Local pre-release audit on 2026-12-25 (`0.3.0.9000`, `--no-tests`, vignettes
   built, `_R_CHECK_SYSTEM_CLOCK_=0`) gave 0 errors | 1 warning (CRAN incoming
   version < 0.3.1 + 403 bot-challenge URLs) | 0 notes (plus 2 INFO lines:
   Imports count and 27.9 MB installed size).
3. `devtools::test()`: 100% green on checkout and tarball.
4. `devtools::check_win_devel()` and `devtools::check_win_release()`.
5. `rhub::rhub_check()`.
6. Confirm zero reverse dependencies against the CRAN database of the day.
7. `spelling::spell_check_package()`: review and refresh `inst/WORDLIST`
   (516 new domain/author terms flagged as of 2026-12-25).
8. `urlchecker::url_check()`: confirm zero 404s and zero invalid `\doi{}`
   links (whep#607 GLEAM DOI is resolved).
9. Resolve the tarball size blocker before submission: current tarball is
   17.68 MB (with vignettes) vs 0.84 MB for CRAN 0.3.1 and the 5 MB CRAN limit.
   `data/polities.rda` alone is 10.24 MB; even without it, `R/` + `tests/` +
   `man/` + remaining `data/` total ~7.4 MB compressed.
-->
