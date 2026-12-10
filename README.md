# ExerciseSignal 1.0.0

Release 1.0.0, the version described in the accompanying manuscript. ExerciseSignal is an R package that contains a Shiny platform, its computational functions and a de-identified project database. Later versions will be released with a change log (CHANGES.md), and each release will be archived with a DOI.

Para apresentar à equipa, abrir COMEÇAR_AQUI.html. Open START_HERE.html in a browser to teach the worked cases offline, without R.

A systems approach to load, response and recovery in exercise tests, exercise tasks and exercise sessions: conventional readings first, then a systems layer (sample entropy at a stated tolerance, DFA α1, coupling, organisation of the load). R/Shiny.

- **Tests**: incremental tests recorded with power. Conventional summary; complexity layer on what power does not explain (residual SD, sample entropy and continuation = exp(−SampEn) at a stated tolerance, DFA α1, HR–SmO2 coupling before and after the load). TRIMP of the test.
- **Tasks**: short bouts of six exercise families (jumps, lunges, push-ups, running, squats, throws), six variations each. Conventional readings: HR rise and the desaturation of each muscle site. A switch adds the spread of peak desaturation over the sites, left–right asymmetry, HR change in the last 30 s, agreement between people on the hardest variation (Kendall's W) and when the difference between muscles appears.
- **Sessions**: exercise sessions. Conventional summary by phase (HR, HR drop, RMSSD, SmO2, THb). Internal load as Banister's training impulse (TRIMP, weighting for men or women), paired with how the load was delivered in time: load pulses per 10 min, burstiness of the intervals between pulses, spread of pulses over the session and evenness of TRIMP. Each repeated set read as a perturbation: cardiac cost, return level, cost index against the first repetition of the same exercise and the point from which the same work cost more; repeatability of the stimulus by cross-sample entropy. Systems layer in fixed 300 s windows (detrended SD, sample entropy at one tolerance and relative to the window, DFA α1).

Under **Data**, choose Tests, Tasks or Sessions, then the project database or a CSV file. Rows of the summary appear only for recorded signals; complexity readings only where they can be computed, each with a descriptive comment.

## Install and run

From the source folder (or the archived release), in R 4.1 or later:

```r
install.packages(c("shiny", "bslib", "plotly", "DT", "writexl", "remotes"))
remotes::install_local("ExerciseSignal_1.0.0.tar.gz")   # or remotes::install_local("path/to/source/folder")
ExerciseSignal::run_app()
```

After the repository is public, `remotes::install_github("<owner>/ExerciseSignal")` will install the same package. Without installing, run `shiny::runApp(".")` from the source folder (needs the `pkgload` package); the root `app.R` is also what a Shiny server or Posit Connect deployment uses. Run in a UTF-8 locale (e.g. `LC_ALL=C.UTF-8`).

The project database (18 HEALTH-UNORTE II incremental tests, 461 task bouts of 34 people and three exercise sessions, de-identified) is installed with the package (`inst/extdata/project/` in the source folder; see its README.md) and is distributed openly with the platform. `run_app(data_dir = ...)` points the platform to another folder with the same structure. The app also accepts CSV uploads and offers templates. Cached analyses ship with the package; if they need to be recomputed, new caches are written to the user's cache folder (`tools::R_user_dir("ExerciseSignal", "cache")`). See GUIDE.md (also in the app, on the Tutorial page) and METHODS.md.

## Run in the browser (no R installation)

The same interface can run entirely in the visitor's browser with Shinylive, which executes R compiled to WebAssembly (webR); nothing is installed and no server computes anything. `Rscript tools/build_shinylive.R` assembles the interface, the functions, the project database and the cached analyses into `shinylive_app/` and exports a static site to `_site/` (needs the `shinylive` package). On GitHub, `.github/workflows/shinylive.yaml` rebuilds the site at every push to `main` and publishes it on GitHub Pages; enable it once under Settings > Pages > Source: GitHub Actions. The first visit downloads webR, the packages and about 15 MB of data and cached analyses, so it starts more slowly than the installed package, and the analyses run more slowly than in native R. Where the webR repository lacks `writexl`, the test export falls back to a CSV of the conventional summary.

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
| `archive/` | (not in the release zip) analyses and prototypes of earlier development versions | no |

## Reproduce

`Rscript reproduce_all.R` reruns the studies of tests, tasks and sessions (with periods found from HR and the sensitivity analyses), the unit and interface tests, the numbers (`results/numbers.json`) and the figures of the manuscript from `inst/extdata/project/`. The last check from a clean copy is recorded in `results/reproduction_check.txt`. `renv.lock` records the package versions used for the manuscript.

## Tests

`R CMD check` runs the unit tests of the built package. From the source folder: `Rscript -e 'testthat::test_local()'` (unit tests), `Rscript tests/interface/test_app.R` (headless interface test) and `Rscript tests/interface/test_export.R` (XLSX export).

## Funding

Projeto HEALTH-UNORTE II - Promoção da Saúde_UNorte: abordagens integradas para prevenir, monitorizar e tratar doenças cardiovasculares, neurológicas, infeciosas e cancro (Aviso NORTE2030-2024-12 - SACCCT - Projetos integrados de ICDT - Consórcio UNORTE) cofinanciado pelo Fundo Europeu de Desenvolvimento Regional (FEDER), através de Incentivos à Investigação, desenvolvimento e inovação, no âmbito do Programa Regional do Norte 2021-2027 [NORTE2030]
