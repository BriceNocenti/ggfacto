## New version 0.5.1

Patch update, shortly after 0.5.0: it fixes problems met in teaching with 0.5.0 during the following week (text too large in interactive graphs, overlapping labels, `ggsave2()` paths), with two small helper functions. Former code keeps working; only the column names of `clust_tab()` change, to those of `tabxplor::tab()`.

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
  - No Error, no Warning, 1 Note: "Days since last update: 3", the reason of this patch update, above.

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
