# Improvement of "Artificial intelligence and firm-level productivity" (Czarnitzki, Fernández and Rammer)

Journal of Economic Behavior and Organization 211 (2023), pages 188 to 205.

**What was improved, and how it was checked: see the report, [IMPROVEMENT-REPORT.md](IMPROVEMENT-REPORT.md).**

This repository holds one improvement made by the census of quantitative analyses of AI and the US economy: R code, written from the article by
the census project, for every step from the survey answers to Table 2, with tests on made-up files. **The code has never run on the survey**, so
it holds no result about firms. Everything is in `improved/`. It holds none of the authors' materials and no input data.

## Where to get the original materials

- **The article** (open access): https://doi.org/10.1016/j.jebo.2023.05.008, also at https://www.ecoom.be/downloads/publications/595. The authors
  published no code. Section 2 of the report lists the places searched.
- **Survey records** (Mannheim Innovation Panel): at the ZEW Research Data Center, on application,
  https://www.zew.de/en/research-data/mannheim-innovation-panel/access-to-data-for-researchers.
- **Questionnaire of 2019**, public, in English: https://www.zew.de/en/research-data/mannheim-innovation-panel/questionnaires.

## Running

R 4.4.0, and for the tests the packages fixest, sandwich and lmtest. From `improved/`:

    ./run_all.sh                            # tests on made-up files and checks of the printed numbers, three to four minutes
    python3 test/second_implementation.py   # a second implementation of the same seven columns, in Python

Section 8 of the report has the commands for a holder of the survey records.
