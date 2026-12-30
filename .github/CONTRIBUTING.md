# Contributing to datareuseR

Thank you for your interest. Questions, errors and ideas are welcome in the
[issues](https://github.com/pablosancheznunez/datareuseR/issues), in English or
Spanish.

## Report an error

Say what you did, what you expected and what happened. The best report has a few
lines of code that anyone can run and, if a file is not read correctly, that
file or its address. Do not attach personal data.

## Propose a change

1. Open an issue first, unless it is a typing error, so that we agree on what is
   needed before you spend time on it.
2. Make the change in a branch, with a test that fails without it.
3. Describe it in `NEWS.md` if users will notice it.
4. Run `devtools::document()` and `devtools::check()`, and open the pull request.

## What the package is, and what it is not

datareuseR takes a person from a dataset to a result that can be repeated and
cited, and explains each step. Proposals are judged by these rules:

* **It does not depend on any one service.** No function needs a certain portal or its
  programming interface, so that nothing breaks when they change.
* **It changes nothing in silence.** Every change made to the data is in a log.
* **It does not say more than the data do.** Explanations include what a result does
  not prove.
* **Few dependencies.** Only 'jsonlite' is needed; other packages are for certain
  formats and are asked for when they are used.
* **English and Spanish.** Every text of the application and of the reports is in both.
* **Everything done in the application can be done with code**, and the application shows it.

Statistical models, dashboards and searches in data portals are out of its scope.

## Style

* Functions for users start with `dr_`, and internal ones with `.dr_`. Names use `snake_case`.
* Lines have up to 120 characters, except for long texts.
* Text outside ASCII is written with `\u` escapes in the files of `R/`.
* Tests check values, not only that there is a result, and do not need the internet.

## Maintenance

Functions, arguments and columns are not renamed or removed without need. When one is,
as the functions to share data in version 2.0.0, the first number of the version goes up
and the news say so. New versions are published when something needs to be fixed, not on
a schedule.

Everyone who takes part is expected to follow the
[code of conduct](CODE_OF_CONDUCT.md).
