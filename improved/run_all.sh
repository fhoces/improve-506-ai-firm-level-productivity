#!/bin/sh
# Everything that can run without the survey data. Run it from this folder.
set -e
mkdir -p out log
Rscript code/03_printed_checks.R > log/printed_checks.txt          # the article's numbers against each other
Rscript test/test_chain.R 2>&1 | tee log/fixture_tests.txt | tail -1   # the code against known answers
Rscript test/make_fixture.R out/fixture                             # the scripts end to end, on made-up files
echo "MADE-UP FILES. This only shows that the scripts run one after the other. Not a result." > log/fixture_end_to_end.txt
Rscript code/01_build_sample.R out/fixture/fixture_firms.csv out/fixture/fixture_panel.csv out/fixture >> log/fixture_end_to_end.txt
Rscript code/02_table2.R out/fixture >> log/fixture_end_to_end.txt
{ echo "SELF TEST of the comparison script: the printed tables against themselves. Not a result."; Rscript code/04_compare.R printed; } > log/compare_self_test.txt
for t in table1 table2 table3 table9 table10 sample sample_log; do mv out/fixture/$t.tsv out/fixture/fixture_$t.tsv; done
echo done
