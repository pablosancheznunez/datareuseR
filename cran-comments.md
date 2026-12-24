## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

## Notes

* Functions that use the internet fail with a message, not an error, and
  their examples run only in interactive sessions.
* `dr_update_tables()` is the only function that writes in the user's file
  space, in `tools::R_user_dir("datareuseR", "cache")`, and only when the user
  calls it. The rest write only to the paths given by the user.
