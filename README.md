# What gives way to play? Video games displace other screens more than sleep or exercise with no cost to wellbeing

[![Manuscript: in preparation](https://img.shields.io/badge/Manuscript-in_preparation-6a3d9a.svg)](https://thomhak.github.io/when-people-play/)
[![Data: Open Play v1.3.1](https://img.shields.io/badge/Data-Open_Play_v1.3.1-1f78b4.svg)](https://doi.org/10.5281/zenodo.24477397)
[![License: MIT](https://img.shields.io/badge/License-MIT-lightgrey.svg)](LICENSE)

Analysis code and manuscript source for our article on what video game play replaces in a day, whether the activity that gives way is cut short or left out, and how that relates to wellbeing. The data are 30 days of 24-hour time-use diaries and daily surveys from US adults who play video games. The first research question compares each person's days with and without play. The second and third relate each daily wellbeing measure to the 24 hours before it, with one Bayesian multilevel model in which every activity enters with whether it happened and, when it did, with its amount relative to the other activities of those hours. Read the authors' version: [HTML](https://thomhak.github.io/when-people-play/) · [PDF](https://thomhak.github.io/when-people-play/index.pdf) · [Word](https://thomhak.github.io/when-people-play/index.docx).

**Authors:** [Thomas Hakman](https://thomashakman.com/) (University of Oxford), [Tamás Andrei Földes](https://orcid.org/0000-0002-0623-9149) (University of Oxford), [Matti Vuorre](https://vuorre.com/) (Tilburg University), [Andrew K. Przybylski](https://www.przybylski.xyz/) (University of Oxford)

## Citation

> Hakman, T., Földes, T. A., Vuorre, M., & Przybylski, A. K. (2026). *What gives way to play? Video games displace other screens more than sleep or exercise with no cost to wellbeing* [Manuscript in preparation].

The fitted models are archived on Zenodo ([10.5281/zenodo.24820394](https://doi.org/10.5281/zenodo.24820394)). The preprint and the code archive will each get a DOI on release (see `CITATION.cff`).

## Data

The data come from the Open Play dataset, release v1.3.1 ([Zenodo](https://doi.org/10.5281/zenodo.24477397)), under CC0 with a no-reidentification clause. They are not included in this repository. The analysis uses the time-use diary and the daily surveys of 1,047 US adults: 13,622 diary days, and 7,452 daily surveys from 646 of them with the 24 hours before each.

Participants who recorded an episode as "Other" typed what they were doing. `other-coding.csv` gives each of these descriptions one of the diary's ten named categories (coded manually); preprocessing applies it before any other step.

## Reproduce

1. Run `make setup` to install the R packages from `renv.lock` and CmdStan 2.39.0.
2. Run `make data` to download Open Play v1.3.1 (tag `v1.3.1`, commit `7e55b04`) into `data/open-play/`.
3. Run `make preprocess` to render `preprocessing.qmd`, every data step from the release to the analysis data. Its printed checks are the validation record of this step.
4. Run `make models` to download the fourteen fitted models from [Zenodo](https://doi.org/10.5281/zenodo.24820394) into `models/` (2 GB, checksums verified against `models.md5`). This step is optional: without it, the first render fits the models itself, one at a time, which takes about an hour on a laptop.
5. Run `make manuscript` to render `index.qmd` to PDF, Word and HTML in `docs/`. With the fitted models in place this takes about five minutes; the results are cached in `output/`. Checks in the code stop the render if a statement in the text no longer matches the numbers.

`make` runs steps 2, 3 and 5, and `make clean` removes every cache, the fitted models included. Results were produced with R 4.5.1, Quarto 1.9.38, brms 2.23.0 and CmdStan 2.39.0.

## Contents

```
index.qmd             Manuscript and all analysis code: every model, number, table and figure
docs/                 The rendered manuscript (HTML, PDF, Word) that GitHub Pages serves
preprocessing.qmd     Every data step, from the Open Play release to the analysis data
other-coding.csv      The category given to each description typed for "Other"
R/helpers.R           Data preparation, models and contrasts
R/fig-helpers.R       Figures
bibliography.bib      References (style: apa.csl)
models.md5            Checksums of the fitted models on Zenodo
Makefile              setup, data, preprocess, models, manuscript, clean
```

## Licence

Code under the [MIT License](LICENSE). Questions: [open an issue](https://github.com/Thomhak/when-people-play/issues) or email thomas.hakman@oii.ox.ac.uk.
