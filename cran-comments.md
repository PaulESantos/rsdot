## Resubmission
This is a resubmission addressing the feedback from CRAN reviewer Leonore Hochhauser:
* Removed single quotes around acronyms (SDOT, PCM, INEI, R) in Title and Description in DESCRIPTION.
* Added reference URLs in angle brackets (`<https://geosdot.servicios.gob.pe/visor/>`, `<https://osf.io/qy4j6/>`) to Description.
* Replaced `\dontrun{}` with `\donttest{}` across remote data-downloading examples, and unwrapped fast local examples (`list_available_layers()`).

## Test environments
* local Windows 11 x64 (build 26300), R 4.6.1 (2026-06-24 ucrt)
* local Windows 11 x64, R 4.6.2 (2026-10-29 ucrt)
* GitHub Actions (windows-latest, ubuntu-latest, macos-latest)

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.
  Maintainer: 'Paul Efren Santos Andrade <paulefrens@gmail.com>'

## Downstream dependencies
There are currently no downstream dependencies on CRAN for this package.

