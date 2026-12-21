In order to keep the package tarball
under 5 MB we omit the package (visual) unit tests
and we omit seven package vignettes.

## Test environments

* win-builder (windows, R devel)
* local (linux, R 4.6.2)
* github actions (linux, R devel)
* github actions (linux, R release)
* github actions (linux, R oldrel)

## R CMD check --as-cran results

OK

## revdepcheck results

We checked 20 reverse dependencies (14 from CRAN + 6 from Bioconductor), comparing R CMD check results across CRAN and dev versions of this package.

 * We saw 0 new problems
 * We failed to check 5 packages

Issues with CRAN packages are summarised below.

### Failed to check

The following packages could not be checked with either the CRAN or dev version of this package
because some of their dependencies (e.g. `V8` and `Rmpi`) failed to install on the local machine:

* countryatlas
* deeptime
* descriptio
* designit
* redist
