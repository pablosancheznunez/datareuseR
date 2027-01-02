# datareuseR 3.3.7

* ZIP files made by Windows are read when the names of the files inside have accents, such as "población.csv".
* A damaged Excel or Word file gives a clear message, or the text that can be read, and not an internal error.
* In the application, a choice of columns that are no longer in the data does not close the session.

# datareuseR 3.3.6

* `dr_join()` and `dr_combine()` match the numbers of two tables when only one of them has decimals. Before, no row was matched.
* Round numbers such as 100000 are no longer written as "1e+05" when they are turned into text: in `dr_stack()`, rules, tests, charts and the application.
* `dr_validate()` finds a number in a list of values written as text, and does not accept a lower limit above the upper one.
* Amounts with "$" or "£", and those with the symbol before the number, are read as numbers.
* Dates written in words, in English or Spanish, are read as dates: "31 de enero de 2024", "January 31, 2024".
* In Markdown files, each item of a list is a paragraph.

# datareuseR 3.3.5

* The application shows the names of the columns as they are in the file: "Año", and not "anio". The code that it writes does the same.
* `dr_read()` has the argument `simple_names` for all the formats. By default, names are still simplified.
* XML files keep the letters with accents in the names of the columns.
* Columns with names that Stata or SPSS reserve, such as "if" or "long", can be exported to them.

# datareuseR 3.3.4

* `dr_aggregate()` and bar charts lost the names of the groups when their column was called "value", "rows", "missing" or "share". Scatter plots lost a column called "group".
* In the application, changing a value and then choosing the decimal mark or the order of the dates left all the pages with an error. A change that no longer fits is now removed, with a notice.
* `dr_test()` writes the mean of some dates as a date, and not as a number of days. Years have no mark for the thousands.
* Numbers with a plus sign, such as "+5.3%", are read as numbers, and the errors of Excel, such as "#DIV/0!", as missing values.
* On screen, the marks of an axis have the decimals they need. In maps of a small place several had the same label, and very small values were shown as 0. Short names of bars, such as "a", were shown as "…".
* A line chart whose values are all zero is drawn without warnings, and `top` must be 1 or more.
* Descriptions say "1 point", and not "1 points".

# datareuseR 3.3.3

These faults could give wrong results:

* Joining tables ignored the signs: "A+" matched "A-", and -5 matched 5. They are now different, as are "<18" and ">18".
* In a data frame with times, a date could become the day before, because the time zone was not taken into account.
* Dates before March 1900 were lost or moved by a day when exported to Excel. They are now written as text.
* In the application, the filter that looks for a text failed with signs such as "+" or "(", and "5.000" also found "51000".
* `dr_test()` treated numbers in a row, such as 101, 102 and 103, as categories.

And these smaller ones were corrected:

* The text "NA", the code of Namibia, is no longer taken for a missing value when reading Excel, grouping, comparing or checking.
* `dr_replication()` stops when two files of code have the same name, instead of leaving one out.
* `dr_licence_normalise()` recognises the full names of the licences, those of Creative Commons also in Spanish.
* The reasons about licences are in Spanish when the rest is.
* Large and very small numbers are written in full in `.tsv`, `.txt`, `.xml`, `.sql` and `.ods` files, not as "1e+05".

# datareuseR 3.3.2

* The application of the website opens PDF files that do not carry their typefaces inside, which stopped it before. If another
  file stops it, it says so and can be opened again.

# datareuseR 3.3.1

* The application of the website opens sooner and downloads half as much. What is needed to read Excel files is loaded only
  when one is opened.

# datareuseR 3.3.0

Reading was measured with real public documents, and these faults were corrected:

* `dr_text()` and `dr_tables()` took up to a minute with a long ODT, Word or HTML document. They now take less than a second.
* `dr_text()` finds the headings written in bold and the names of the parts of a law ("Article 5", "CHAPTER II"), in PDF, Word and ODT.
* The questions of a form followed by dots are no longer taken for an index and left out.
* Text written vertically in a PDF, such as the stamp of an electronic signature, no longer breaks the paragraphs. It is left out, and the log says so.

# datareuseR 3.2.0

* The example data are also in Spanish: `dr_example("prestamos_csv")`, `"municipios_csv"` and `"personal_csv"`.
  The application opens them when it is in Spanish.
* The website has the same four steps as the application: check, prepare, explore and save.
* The assessment sheet of the website has its own criteria for documents, as the application does.

# datareuseR 3.1.1

* The texts of the application, the assessment and the guides are more precise, in English and Spanish.

# datareuseR 3.1.0

* `dr_text()` reads the text of a document, by paragraphs, with the page and the section of each one.
  It reads PDF files (with the package 'pdftools'), Word, ODT, HTML and plain text. In a PDF it puts
  paragraphs and columns together, and takes out what is repeated at the edges of the pages.
* `dr_find()` looks for words in a document and gives each passage with its place. `dr_words()` counts
  the words that are used most.
* The application opens documents: you can read them, search them, choose sections, combine several,
  assess them and cite them. If a document has text and tables, you choose what to open.
* `dr_assess()` has its own questions and measures for documents, and `dr_source()` has `type`, so that
  `dr_cite()` cites a document as such.
* `dr_example("report")` and `dr_example("informe")` are two invented documents to practise with.

# datareuseR 3.0.1

* The application no longer leaves out a file in silence. If you open several and one cannot be read,
  it says which one and why, and opens the others.
* A file with a single column is opened with a notice, because it may be a text and not a table.
* The tables of groups and trends separate the thousands, like the rest of the application.

# datareuseR 3.0.0

* The package no longer uses the internet: it works with the files that you give it. The functions to
  open links and identifiers, `dr_locate()`, `dr_download()` and `dr_verify()`, have been removed.
  The last version with them is 2.2.0, in the history of the repository on GitHub.
* In the application you drag one or several files, or choose them. The page "Citation and code"
  asks where the file comes from, and writes its citation. Each file that is combined can have its own
  origin, so that their licences are compared and all of them are cited.
* `dr_source()` returns a simple table and only needs the title. `dr_read()` has the argument
  `source`, so that charts, reports and the assessment know where the data come from.
* `dr_reuse()` takes the path of a file and its `source`.
* `dr_replication()` copies the original files and writes their hashes, to check them later.
* `dr_chart_export()` no longer writes a web page that needed the internet to be seen.
* `dr_openrefine()` only talks to an OpenRefine that runs on your computer.

# datareuseR 2.2.0

* `dr_assess()` prepares a reasoned assessment of whether some data are suitable for a
  purpose, with eight criteria: permission, origin, meaning, who and what is missing, errors,
  comparability, people and traceability. It measures what can be measured, such as gaps
  concentrated in some groups, a 999 that may mean "no data", sudden jumps in a series or
  rows that could single out a person, and leaves the rest as questions. With the answers
  and the decision, it is saved for Word, LibreOffice or the web.
* `dr_read()` opens the tables of a Word document (`.docx`), of a LibreOffice text (`.odt`)
  and of a web page saved as a file, and `dr_tables()` lists them to choose one. A PDF file
  gets an explanation of what to do.
* The application has four steps that are always in view, instead of a menu of thirteen
  sections, a page for the assessment, and a list to choose the table of a document or the
  sheet of an Excel file. It has been redrawn, also for phones.
* The checklist of the website is now a sheet to assess some data with evidence, for
  students, teachers and researchers, which is saved as a PDF.

# datareuseR 2.1.1

* `dr_read()` takes about half the time with a CSV file of 50,000 rows, and writing a CSV file,
  about a fifth. The data are read as before.
* JSON, GeoJSON and JSON Lines files with the name of a CSV file, as some portals serve them,
  are read as what they are. Before, they became a table with thousands of columns, and reading
  them could take minutes.
* A file that would have more than 16,384 columns, the maximum of Excel, stops with a message.

# datareuseR 2.1.0

* `dr_read()` and `dr_clean_csv()` join the names of the columns when they are in two rows,
  such as a year over "men" and "women", in CSV and Excel files. Before, the upper row was
  lost and the columns were called `men`, `women`, `men_1` and `women_1`. They are joined only
  when there is no doubt, and the change is written down with the others.
* Notes under a table that starts with years or codes are taken out also when an empty row or
  their text shows that they are not part of it.
* New exercise for the classroom: adapting data and respecting their licence.

# datareuseR 2.0.0

* The package is now only about reusing data. The part to share data of your own, with the
  functions whose name starts with `ds_`, has been removed. The last version with it is
  1.2.6, in the history of the repository on GitHub.
* `dr_adapt()` corrects values, sorts the rows, keeps some columns and renames them, and
  writes down every change. In the application, the page Filters is now Adapt: it does the
  same, shows how the data look, and any change can be taken away.
* That page also says what the licence of the data lets you do: copy and publish them, change
  or combine them, and use them to earn money.
* When several datasets are combined in the application, the changes made before are part of
  the result.
* The website has a checklist with what a dataset must have, and must not have, to be reused.
* The texts of the application and of the website are clearer, in both languages, and use
  the same words for the same things.
* The help page of `dr_app()` no longer mentions a search for data, which does not exist.
* What changed in versions 1.0.0 to 1.2.6 is in the
  [history of this file](https://github.com/pablosancheznunez/datareuseR/commits/main/NEWS.md).
