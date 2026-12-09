# Introduction:

This repository contains all working data, scripts, and documentation used to produce my capstone project for the M.S. Data Science degree. The aim is that the repo will demonstrate my ability to create reproducible research and documentation that can be shared and iterated on by other professionals. In order to achieve that, I will leverage the benefits of R's vast library of open source packages, quartos robust report formatting and typsetting capabilities, and git's version managemnt paradigm all from within the open source Positron IDE. 

## more to follow!

More information:
- [GitHub](https://happygitwithr.com/index.html)
- [git](https://git-scm.com/)
- [R](https://www.r-project.org/)
- [Positron](https://positron.posit.co/)

## Final project files

- Final report: `mfazio_capstone.qmd` and `mfazio_capstone.pdf`. The source includes the five chapters in `5-report/`.
- Final presentation: `6-presentation/fazio-capstone-wide.pptx` and the matching PDF.
- Supporting presentation source: `capstone-presentation.qmd`. This contains the earlier analysis slides. Use `quarto render capstone-presentation.qmd --to revealjs` for an HTML presentation. Its HTML layout containers are not fully supported by PowerPoint export; use the final PowerPoint listed above for the completed presentation.
- Analysis workflow: `3-scripts/1-functions.r` through `3-scripts/6-report-figures.R`.
- Current water-quality coverage and processing counts: `4-tables-and-figures/tables/results-2026-11-30/water-quality-coverage.csv`.
- Saved interpolation validation pairs and run details: `2-data/models/ipdw-validation-pairs/`. Recruitment results in this historical run are excluded from the final four-predictor figure.

Render the report from the repository root with `quarto render mfazio_capstone.qmd`. Required Elsevier resources are provided by `_extensions/quarto-journals/elsevier/`.
Generated caches, temporary review files, and intermediate report renders are excluded from Git.
