## New version 0.5.0

Minor update: new arguments for correspondence analysis and graphs, and richer tooltips. No change breaks former code.

## Test environments
* local WSL2 Ubuntu install, R 4.6.1

* github Actions (PR merge) : <FILL>
  - macOS, R-release
  - Microsoft Windows Server, R-release
  - Ubuntu Linux LTS, R-devel
  - Ubuntu Linux LTS, R-release
  - Ubuntu Linux LTS, R-oldrel-1

* win-builder (R-devel): <FILL>

* rhub: <FILL>
  Platforms run: nold, atlas, mkl, donttest, ubuntu-next, ubuntu-release.

## R CMD check results
* local (devtools::check(manual = TRUE, remote = TRUE, incoming = TRUE)):
  - No Error, no Warning, no Note.

* local, with `_R_CHECK_DEPENDS_ONLY_=true` (the `nosuggests` check):
  - No Error, no Warning, no Note.

* github Actions :
  - <FILL>

* win-builder
  - <FILL>

* rhub
  - <FILL>

## Downstream dependencies
There are currently no downstream dependencies for this package.
