## Resubmission interval

This update follows 0.5.1 closely to fix a load failure. The CRAN binary of
mixtime 0.5.1 fails to load with S7 0.2.2 if ggplot2 or tsibble is loaded, so
this release requires S7 (>= 1.0.0).

## Test environments
* local ubuntu 24.04 install, R 4.6.2

## R CMD check results

0 errors | 0 warnings | 1 note

* Days since last update: 4

## Revdep checks

The only reverse dependency, ggtime (1.2.0), was checked with no problems found.
