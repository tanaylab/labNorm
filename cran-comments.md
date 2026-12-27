## Submission

This is an update from 1.0.1, the version on CRAN, to 1.0.4. Versions 1.0.2 and 1.0.3 were released only on GitHub.

It fixes both problems on the CRAN check page of 1.0.1:

* The error in the "donttest" additional issue: `ln_plot_dist()` failed with ggplot2 >= 3.5.0.
* The "Lost braces in \itemize" NOTE in `ln_quantile_value.Rd`.

## Test environments

* AlmaLinux 8.10, R 4.4.1 (local)
* Ubuntu 26.04, R 4.6.2 (GitHub Actions)
* Windows Server 2022, R 4.6.2 (win-builder)

## R CMD check results

0 errors | 0 warnings | 1 note

* Possibly invalid URL <https://tanaylab.weizmann.ac.il/labs/>: the page exists. The server does not send its intermediate certificate, so libcurl can't verify the connection.

## Reverse dependencies

There are no reverse dependencies.
