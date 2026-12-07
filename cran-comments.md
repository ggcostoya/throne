## Submission

This is the first submission of throne to CRAN.

## Test environments

* local Ubuntu 24.04, R 4.6.2
* GitHub Actions: macOS (release), Windows (release), Ubuntu (devel, release, oldrel-1)
* win-builder (devel)
* macOS builder (release)

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.
* Possibly invalid URL (analog.com, libcurl error 92): the site rejects
  automated requests; the link works in a browser (see below).

## Notes for the reviewer

* The vignettes cover the R part of the workflow and run on the example data
  shipped with the package. The field-workflow tutorials (with photos) and a
  worked example on the full case-study data are kept on the package website
  only, to keep the package small: https://ggcostoya.github.io/throne/
* URL checks may report 403 or timeouts for stackoverflow.com,
  stats.stackexchange.com, analog.com and the DOI of the accompanying paper
  (which redirects to Wiley). These sites block automated requests; the links
  work in a browser.
