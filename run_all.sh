#!/bin/sh
# Rebuilds everything from the workbook in ../RAW_DATA (read only). About one minute.
set -e
cd "$(dirname "$0")"
Rscript R/02_replicate.R   # reproduce the published index
Rscript R/03_level_step.R  # diagnosis, the added step, checks
Rscript R/07_rules.R & RULES=$!   # the soft minimum and the dependency map, compared with the published penalty
Rscript R/05_versions.R    # versions of the index, DE and EE, data for the interactive figures
wait $RULES
Rscript R/04_figures.R     # static figures for the Word version
node explorer/test.js      # browser calculation = R calculation
quarto render index.qmd --to html   # index.html, the web page
quarto render index.qmd --to docx   # report.docx, linked from the page
