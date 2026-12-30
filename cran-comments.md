## Submission

This is a new release. An earlier version was in the incoming queue in
November 2026 and was withdrawn at my request, together with my other packages.
I am sorry for that. This is now the only package that I submit.

## R CMD check results

0 errors | 0 warnings | 1 note

* New submission.

## What the package adds

It joins the steps of reusing data published by others, so that their source, their licence and
the log of changes go with them from the first file to the citation. `dr_assess()` measures in the
data what can call a reuse into question (uneven gaps, codes that hide missing values, breaks in a
series, rows that single out a person, uses that the licence does not allow) and puts it next to
the questions that the measures cannot answer. Other packages go further in each of these steps;
this one joins them for someone who has to decide on a reuse and explain why.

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
