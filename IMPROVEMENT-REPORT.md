# Improvement report: Artificial intelligence and firm-level productivity

| | |
|---|---|
| Study | Artificial intelligence and firm-level productivity |
| Authors | Dirk Czarnitzki, Gastón P. Fernández and Christian Rammer, 2023 |
| Version used | Journal of Economic Behavior and Organization 211, pages 188 to 205, https://doi.org/10.1016/j.jebo.2023.05.008 (open access, copy read at https://www.ecoom.be/downloads/publications/595). Page numbers are the printed ones |
| Census score before | 2 of 6: method described in detail; no code or data published |
| Census score after | 3 of 6: code now exists, and the data are not public; mark "our code" |
| Date | 23 December 2026 |
| Done by | Fable 5.2 (plan, 21 November 2026) and Claude Opus 5.6 (update of the plan, code, report), under the census project's improvement protocol. Checked by a second agent, also Claude Opus 5.6 |
| Cost | 5.93 dollars at API list prices: 3.72 for the searches, the code and its checks and 2.21 for the second check and this repository |

## 1. Summary
The authors describe their method in detail and published no code. This work adds code, written from the article, for every step
from the survey answers to Table 2. **It has never run on the survey**, whose records are at a research data center, so none of
the article's results is confirmed or contradicted here.

## 2. What the authors published
The article only. Its data statement says the data can be accessed at the Research Data Center of ZEW Mannheim (page 202). It
does not mention code.

Places searched for a package:

- 18 November 2026: EconStor, Zenodo, GitHub, OSF, Harvard Dataverse and two web searches. Nothing.
- 23 December 2026: DataCite (Harvard Dataverse, openICPSR, Zenodo, Dryad, Mendeley Data), GitHub, the authors' centre, EconPapers,
  the Mannheim repository. Papers only.
- Not seen: the publisher's own page of the article (it refused a script in November) and one author's institute page (refused).

## 3. What was improved
- `code/01_build_sample.R` makes the variables of Table 1 (page 194) from the survey answers: AI use from the question in Figure 1,
  inputs and sales in logs, controls, past software spending with its missing-value dummy, 17 industry groups, three instruments.
- `code/02_table2.R` computes the seven columns of Table 2, the first stages of Table 3, and Table 10 (the same without software).
- `code/functions.R` holds the estimators: least squares, two-stage least squares, robust errors, first-stage F, Hansen's J and
  entropy balancing on mean, standard deviation and skewness.
- `code/04_compare.R` sets the results of a future data holder beside the printed numbers, cell by cell.
- `code/03_printed_checks.R` checks the article's printed numbers against each other. This part needs no data.

## 4. How it was checked
One agent wrote and ran everything. A second agent read the article again, ran everything again, and wrote the variables and the seven
columns a second time in Python: on the made-up files both give the same AI coefficients, standard errors and first-stage F
(`test/second_implementation.py`).

**The code, on made-up files with known answers: 29 of 29 tests pass** (`out/fixture_tests.tsv`). They test the code and say nothing about firms.

- Built variables equal the ones used to make the files. Firms with a known problem are dropped or kept as the settings say.
- Two-stage least squares recovers the coefficients that were set, and its 95 percent interval covers them at the right rate.
- Coefficients and robust errors equal those of the R packages fixest and sandwich. The first-stage F equals lmtest's.
- After balancing, the three moments are equal in both groups.

The tests that ask for the set coefficient leave each firm out of the industry count of AI users. In the made-up files a count that
includes the firm moves with the firm's own error term, and two of these tests failed with it. The default stays the article's definition, a plain count.

**The article's printed numbers against each other** (`out/printed_checks.tsv`). Most agree:

| Check | Result |
|---|---|
| Table 2: its least squares and two-stage columns imply the same link between AI use and each of six controls | agree, 6 of 6 |
| Tables 2 and 4: stars against coefficient over standard error | agree, 58 of 58 and 36 of 36 |
| Column 1 of Table 2 against column 1 of Table 10 | the same |
| Table 9: non-users and AI users against Table 1 | agree |
| Tables 4, 5, 7 and 10: second degrees of freedom of the F test against the number of firms and regressors | agree |

In five places the printed numbers do not agree. A data holder needs to know them to compare results. They do not show which number is meant, and they say nothing
about the estimates:

- **F test under Table 2** (page 197). The note prints F(5, 5816). Three instruments, 5,851 firms and the listed regressors give F(3, 5823),
  which is what Table 4 prints. The note of Table 10 also prints 5 as the first number for its unweighted columns.
- **Labels of the software variables** (pages 197 and 198). Column 2 of Table 2 and column 1 of Table 4 have nearly the same coefficients for
  every control, and the software row is lnAVGSOFT in one and lnPASTSOFT in the other. The same holds for column 3 and column 2.
- **Table 10** (page 203). The row under TECHIMP, where its standard errors stand, prints the AI coefficients of the same columns.
- **Table 9** (page 202). The first row prints 233, 5 and 239, and the last column adds to 5,852. The percentage printed there, 4.07, fits 238.
- **Table 3** (page 197). The RESIST coefficient in column 3, 0.079 (0.032), has three stars. The ratio is about 2.5, and the 1 percent level needs 2.58.

The two-stage R-squared values were not used: they can be computed in more than one way, and the article does not say which.

## 5. What it does not do
- It does not reproduce any number of the article. Numbers in files named "fixture" come from made-up firms and mean nothing.
- It does not cover Tables 4 to 8 (intensity of AI use, first differences, value added).
- It does not judge the method or the results of the article.

## 6. Choices the paper does not state
All are in `out/choices.tsv`, and most are settings in `config/switches.tsv`. Those most likely to matter:

| Choice | Default | Other option |
|---|---|---|
| Outliers and erroneous answers: the article gives no rule | none removed | the ranges of Table 1 |
| Last year of the industry count of AI users: 2017 in Table 1, 2018 in the text | 2017 | 2018 |
| Firms in that count | all that answered, the firm itself included | the sample only; the firm left out |
| Firms with no survey answer on innovation spending from 2011 to 2017 | dropped | set to zero |
| Software spending of 2017: total in Table 1, per employee in the text | total | per employee |
| Employees: full-time in Table 1, all employed persons in the survey question | as the data holder maps them | none |
| Scale of the balancing weights | non-users weigh as much as users | as much as their own number |
| Division 18, printing, named in two groups of Table 9 | group 7 | group 12 |

## 7. How to get the data
- **Survey records:** Mannheim Innovation Panel, survey of 2019 (year 2018) and the panel of 2011 to 2017. Researchers apply to the ZEW Research
  Data Center: https://www.zew.de/en/research-data/mannheim-innovation-panel/access-to-data-for-researchers. The page lists work at the
  center, remote desktop, and an anonymised scientific use file. Nobody applied for this work.
- The address printed in the article gave "not found" on 23 December 2026.
- **Questionnaire of 2019, public, in English:** https://www.zew.de/en/research-data/mannheim-innovation-panel/questionnaires. It was used to
  settle how the questions are asked. It has no question on the year the firm was founded, so that comes from another source.

## 8. How to run it
R 4.4.0. The code needs no package. The tests also use fixest 0.14.0, sandwich 3.1.1 and lmtest 0.9.40.

From the folder `improved/`:

- Without the data: `./run_all.sh` (three to four minutes), then `python3 test/second_implementation.py` (Python 3 with numpy, pandas and scipy).
- With the data: put the real column names in `config/variables.tsv` (the present ones are placeholders), then
  - `Rscript code/01_build_sample.R <firms.csv> <panel.csv> out/run`
  - `Rscript code/02_table2.R out/run`
  - `Rscript code/04_compare.R out/run`

## 9. Files
- `code/`: the four steps and the estimators.
- `config/`: column names, settings, industry groups.
- `printed/`: Tables 1, 2, 3, 4, 9 and 10 as printed, typed and checked against the PDF by `test/check_transcription.py`.
- `test/`: the script that makes the made-up files, and the tests.
- `out/`: test results, checks of the printed numbers, choices.
- `log/`: the last run.
