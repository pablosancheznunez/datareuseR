## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

## Notes

* When a service on the internet does not answer, functions stop with an
  informative message. Their examples run only in interactive sessions, and
  no test or vignette needs the internet.
* `dr_openrefine()` sends data only to the address given by the user, by
  default a program on their own computer.
* `dr_update_tables()` is the only function that writes in the user's file
  space, in `tools::R_user_dir("datareuseR", "cache")`, and only when the user
  calls it. The rest write only to the paths given by the user.
