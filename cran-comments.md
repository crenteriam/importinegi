## Summary

This is a major update (1.2.1 -> 2.0.0). The package was rewritten: downloads
use 'httr2', each function was replaced or extended, and 'data.table', 'dplyr',
'haven' and 'rio' are no longer imported ('sf' is now suggested). This fixes the
NOTE reported for 1.2.1 on the r-devel-linux-x86_64-fedora flavors ("Namespaces
in Imports field not imported from").

## Test environments

* GitHub Actions: Ubuntu (R-devel, R-release, R-oldrel, R 4.1), macOS
  (R-release) and Windows (R-release)
* Ubuntu, R-devel: R CMD check --as-cran with the PDF manual
* win-builder (R-devel)

## R CMD check results

0 errors | 0 warnings | 0 notes

## Comments

* The documentation, including Title and Description, is in Spanish
  (Language: es). The package gives access to the open data of Mexico's
  national statistics office (INEGI), and its users are Spanish speakers.
* Examples that download data are wrapped in \dontrun{}. They download files
  from INEGI's website (from a few MB to several hundred MB; some need several
  GB of memory), so they cannot run within the check time limits or without
  Internet access. The help page of each download function has an example that
  runs offline.
* Tests do not use the Internet on CRAN: they read small sample files included
  in the package.
* Ten functions of version 1.2.1 were replaced; NEWS.md lists each one with its
  replacement. There are no reverse dependencies.
