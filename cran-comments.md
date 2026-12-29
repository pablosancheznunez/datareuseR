## Submission

This is a new release. An earlier version was in the incoming queue in
November 2026 and was withdrawn at my request, together with my other packages.
I am sorry for that. This is now the only package that I submit.

## R CMD check results

0 errors | 0 warnings | 1 note

* New submission.

Possibly misspelled words in DESCRIPTION, if reported, are proper names:
Sweeney, DCAT-AP, DataCite.

## Notes

* Examples, tests and vignettes do not need the internet. It is only used when
  the user gives an address or a persistent identifier; if the service does not
  answer, functions stop with an informative message. Those examples run only in
  interactive sessions.
* The longest tests, those of the 'shiny' application, are skipped on CRAN; they
  run on GitHub Actions on Windows, macOS and Linux.
* No usage data are collected or sent.
* `dr_openrefine()` sends data only to the address given by the user, by
  default a program on their own computer.
* Functions write only to the paths given by the user.
