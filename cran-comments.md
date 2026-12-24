## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

## Notes

* The package works without the internet. It is only used when the user gives
  an address or a persistent identifier, and then functions stop with an
  informative message if the service does not answer. Those examples run only
  in interactive sessions, and no test or vignette needs the internet.
* `dr_openrefine()` sends data only to the address given by the user, by
  default a program on their own computer.
* Functions write only to the paths given by the user.
