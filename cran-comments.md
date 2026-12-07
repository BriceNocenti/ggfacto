## New version 0.5.1

Patch update, shortly after 0.5.0: it fixes problems met in teaching with 0.5.0 during the following week. Former code keeps working.

## Test environments
* local WSL2 Ubuntu install, R 4.6.1

* github Actions (PR merge) : [https://github.com/BriceNocenti/ggfacto/actions/runs/47909072965](https://github.com/BriceNocenti/ggfacto/actions/runs/47909072965)
  - macOS, R-release
  - Microsoft Windows Server, R-release
  - Ubuntu Linux LTS, R-devel
  - Ubuntu Linux LTS, R-release
  - Ubuntu Linux LTS, R-oldrel-1

* win-builder (R-devel): [https://win-builder.r-project.org/3tqypJWX60f8/](https://win-builder.r-project.org/3tqypJWX60f8/)

* rhub: [https://github.com/BriceNocenti/ggfacto/actions/runs/47909172008](https://github.com/BriceNocenti/ggfacto/actions/runs/47909172008)
  Platforms run: nold, atlas, mkl, donttest, ubuntu-next, ubuntu-release.

## R CMD check results
* local (devtools::check(manual = TRUE, remote = TRUE, incoming = TRUE)):
  - No Error, no Warning, 1 Note: "Days since last update: 3", the reason of this patch update, above.

* local, with `_R_CHECK_DEPENDS_ONLY_=true` (the `nosuggests` check):
  - No Error, no Warning, no Note.

* github Actions :
  - No Error, no Warning, no Note.

* win-builder
  - No Error, no Warning, 1 Note: "Days since last update: 3", as above.

* rhub
  - No Error, no Warning, no Note.

## Downstream dependencies
There are currently no downstream dependencies for this package.
