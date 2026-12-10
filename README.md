# ExerciseSignal 1.0.0

Release 1.0.0, the version described in the accompanying manuscript. ExerciseSignal is an R package that contains a Shiny platform, its computational functions and a de-identified project database. Later versions will be released with a change log (CHANGES.md), and each release will be archived with a DOI.

A systems approach to load, response and recovery in exercise tests, exercise tasks and exercise sessions: every record is read with a conventional summary first, and a switch on each page adds a systems view of how the response was organised. Release 1.0.0 is an educational demonstration with the project database.

- **Tests**: incremental cycling tests recorded with power. Conventional summary and TRIMP of the test; the systems view reads what power does not explain (residual SD, sample entropy and continuation = exp(−SampEn) at a stated tolerance, DFA α1) and HR–SmO2 coupling before and after the load.
- **Tasks**: bouts of 60–120 s of six exercise families (jumps, lunges, push-ups, running, squats, throws), six variations each. Conventional readings: HR rise, TRIMP of the bout and the desaturation of each muscle site. The systems view, built for short series, reads distribution (spread of peak desaturation, left–right asymmetry), timing (spread of the half-response times of heart and sites), coordination (participation ratio: how many temporal patterns describe the variation across sites), stability (HR change in the last 30 s), agreement between people on the hardest variation (first choice, Kendall's W) and when the difference between muscles appears. Sites whose SmO2 jumps by 20 percentage points or more in one second are flagged.
- **Sessions**: exercise sessions. Conventional summary by phase (HR, HR drop, RMSSD, SmO2, THb), TRIMP (weighting by the athlete's sex, fixed in the demonstration) and the cardiac cost of each set. The systems view shows how the load was organised in time (load pulses per 10 min, burstiness of the gaps between pulses, spread of the pulses over five parts, evenness of the TRIMP), the cost index of repeated sets with the cross-sample entropy of their responses, and fixed 300 s windows (detrended SD, sample entropy at one tolerance and relative to the window, DFA α1).
- **Tutorial** (last tab; the opening page links to it): what the conventional summary and the systems view each answer, six properties of the systems view (distributed, timed, coordinated, changing, organised, individual), six worked cases that open the right page with the right selection, the order demonstration (the same 181 values in five orders) and the guide to the indicators.

Each page opens with a short explanation of both views, each plot carries a note on how to read it, and each indicator has an (i) button that opens a short note on what it is and how to read it. The sex used for the TRIMP weighting and the maximal heart rate are fixed in the demonstration.

## Install and run

From the source folder (or the archived release), in R 4.1 or later:

```r
install.packages(c("shiny", "bslib", "plotly", "DT", "remotes"))
remotes::install_local("ExerciseSignal_1.0.0.tar.gz")   # or remotes::install_local("path/to/source/folder")
ExerciseSignal::run_app()
```

After the repository is public, `remotes::install_github("<owner>/ExerciseSignal")` will install the same package. Without installing, run `shiny::runApp(".")` from the source folder (needs the `pkgload` package); the root `app.R` is also what a Shiny server or Posit Connect deployment uses. Run in a UTF-8 locale (e.g. `LC_ALL=C.UTF-8`).

Release 1.0.0 is a demonstration: the platform reads only the project database installed with the package (18 HEALTH-UNORTE II incremental tests, 461 task bouts of 34 people and three exercise sessions, de-identified; `inst/extdata/project/` in the source folder, see its README.md), which is distributed openly with the platform. Uploads of other records are not part of this release. Cached analyses ship with the package; if they need to be recomputed, new caches are written to the user's cache folder (`tools::R_user_dir("ExerciseSignal", "cache")`). The Tutorial page explains the platform with worked cases and holds the guide to the indicators (GUIDE.md); METHODS.md gives the formulas.

## Run in the browser (no R installation)

The same interface can run entirely in the visitor's browser with Shinylive, which executes R compiled to WebAssembly (webR); nothing is installed and no server computes anything. `Rscript tools/build_shinylive.R` assembles the interface, the functions, the project database and the cached analyses into `shinylive_app/` and exports a static site to `_site/` (needs the `shinylive` package). On GitHub, `.github/workflows/shinylive.yaml` rebuilds the site at every push to `main` and publishes it on GitHub Pages; enable it once under Settings > Pages > Source: GitHub Actions. The site carries the ExerciseSignal emblem as its tab and bookmark icon (also when added to a phone's home screen). The first visit downloads webR, the packages and about 15 MB of data and cached analyses, so it starts more slowly than the installed package, and the analyses run more slowly than in native R.

## Source folder

| Folder or file | Content | In the built package |
|---|---|---|
| `R/` | functions of the platform (readings, models, plots) and `run_app()` | yes |
| `inst/app/` | the Shiny interface (`app.R`) and its pages (`www/`) | yes |
| `inst/extdata/project/` | project database; `inst/extdata/cache/` cached analyses | yes |
| `tests/testthat/` | unit tests, run by `R CMD check` | yes |
| `tests/interface/` | headless test of every output of the interface; export test | no |
| `analysis/`, `reproduce_all.R` | studies, numbers and figures of the manuscript | no |
| `results/`, `figures/` | outputs of `reproduce_all.R`; screenshots | no |
| `tools/` | browser build (Shinylive), screenshots, lockfile, help page and ASCII helpers | no |
| `archive/` | analyses and prototypes of earlier development versions, not run | no |

## Reproduce

`Rscript reproduce_all.R` reruns the studies of tests, tasks and sessions (with periods found from HR and the sensitivity analyses), the unit and interface tests, the numbers (`results/numbers.json`) and the figures of the manuscript from `inst/extdata/project/`. The last check from a clean copy is recorded in `results/reproduction_check.txt`. `renv.lock` records the package versions used for the manuscript.

## Tests

`R CMD check` runs the unit tests of the built package. From the source folder: `Rscript -e 'testthat::test_local()'` (unit tests), and `Rscript tests/interface/test_app.R` (headless interface test of every output, every worked case and both views).

## Funding

Projeto HEALTH-UNORTE II - Promoção da Saúde_UNorte: abordagens integradas para prevenir, monitorizar e tratar doenças cardiovasculares, neurológicas, infeciosas e cancro (Aviso NORTE2030-2024-12 - SACCCT - Projetos integrados de ICDT - Consórcio UNORTE) cofinanciado pelo Fundo Europeu de Desenvolvimento Regional (FEDER), através de Incentivos à Investigação, desenvolvimento e inovação, no âmbito do Programa Regional do Norte 2021-2027 [NORTE2030]
