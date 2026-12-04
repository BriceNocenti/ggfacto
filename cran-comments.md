## New version 0.5.0

Minor update: new arguments for correspondence analysis and graphs, and richer tooltips. No change breaks former code.

## Test environments
* local WSL2 Ubuntu install, R 4.6.1

* github Actions (PR merge) : [https://github.com/BriceNocenti/ggfacto/actions/runs/47299311387](https://github.com/BriceNocenti/ggfacto/actions/runs/47299311387)
  - macOS, R-release
  - Microsoft Windows Server, R-release
  - Ubuntu Linux LTS, R-devel
  - Ubuntu Linux LTS, R-release
  - Ubuntu Linux LTS, R-oldrel-1

* win-builder (R-devel): [https://win-builder.r-project.org/20Rwby9aM3tB/](https://win-builder.r-project.org/20Rwby9aM3tB/)

* rhub: [https://github.com/BriceNocenti/ggfacto/actions/runs/47301036435](https://github.com/BriceNocenti/ggfacto/actions/runs/47301036435)
  Platforms run: nold, atlas, mkl, donttest, ubuntu-next, ubuntu-release.

## R CMD check results
* local (devtools::check(manual = TRUE, remote = TRUE, incoming = TRUE)):
  - No Error, no Warning, no Note.

* local, with `_R_CHECK_DEPENDS_ONLY_=true` (the `nosuggests` check):
  - No Error, no Warning, no Note.

* github Actions :
  - No Error, no Warning, no Note.

* win-builder
  - No Error, no Warning, no Note.

* rhub
  - No Error, no Warning, no Note.

## Downstream dependencies
There are currently no downstream dependencies for this package.
