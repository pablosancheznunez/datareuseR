# Contributing to datareuseR

Thank you for your interest. Questions, errors and ideas are welcome in the
[issues](https://github.com/pablosancheznunez/datareuseR/issues), in English or
Spanish.

## Report an error

Say what you did, what you expected and what happened. The best report has a few
lines of code that anyone can run and, if a file is not read correctly, that
file. Do not attach personal data.

## Propose a change

1. Open an issue first, unless it is a typing error, so that we agree on what is
   needed before you spend time on it.
2. Make the change in a branch, with a test that fails without it.
3. Describe it in `NEWS.md` if users will notice it.
4. Run `devtools::document()` and `devtools::check()`, and open the pull request.

## What the package is, and what it is not

datareuseR takes a person from some data or a document to a result that can be repeated and
cited, and explains each step. Proposals are judged by these rules:

* **It does not use the internet.** It works with files, so nothing breaks when a website changes.
* **It changes nothing in silence.** Every change made to the data is in a log.
* **It does not say more than the data do.** Explanations include what a result does
  not prove.
* **Few dependencies.** Only 'jsonlite' is needed; other packages are for certain
  formats and are asked for when they are used.
* **English and Spanish.** Every text of the application and of the reports is in both.
* **Everything done in the application can be done with code**, and the application shows it.

Statistical models, dashboards, and searching for data or downloading them are out of its scope.

## Style

* Functions for users start with `dr_`, and internal ones with `.dr_`. Names use `snake_case`.
* Lines have up to 120 characters, except for long texts.
* Text outside ASCII is written with `\u` escapes in the files of `R/`.
* Tests check values, not only that there is a result.

## Maintenance

Functions, arguments and columns are not renamed or removed without need. When one is,
as the functions to download data in version 3.0.0, the first number of the version goes up
and the news say so. New versions are published when something needs to be fixed, not on
a schedule.

## Treating each other well

Everyone is welcome, whatever their experience, age, gender, origin, language, disability, religion or
orientation. Be patient with those who are learning, and discuss ideas, not persons. Insults,
harassment and publishing private data of others are not accepted. If it happens, write to the
maintainer, whose address is in the [DESCRIPTION](../DESCRIPTION) file.
