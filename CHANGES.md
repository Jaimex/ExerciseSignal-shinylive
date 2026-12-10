# ExerciseSignal changes

## 1.0.0 (release described in the manuscript)

First public release. It corresponds to internal development build 8.2.0 with the wording changes below; the development builds listed after it (2.0 to 8.2) are kept as history.

- Layout on large screens: the navbar and the page content are capped at 1380 px and centred, so plots keep proportions in which trends can be read when the window is maximised; more space between the logo and the menus; plot legends sit below the x-axis title instead of over it.
- New logo (www/exercisesignal_logo.png, white background made transparent and trimmed), shown larger (82 px) with larger main menus. The emblem of the logo is the tab and bookmark icon: favicon.ico (16-64 px), favicon-16/32.png, apple-touch-icon.png (180 px), icon-192/512.png and site.webmanifest in www/, linked from the head of the app; tools/build_shinylive.R copies them to the root of the browser version and links them from its index.html, because a bookmark takes the icon of the top-level page.
- Final proof wording. The coordination reading is described as the number of temporal patterns needed to describe the variation across sites: a participation ratio near 1 means one dominant pattern (sites can contribute to it in opposite directions), and the maximum is the number of sites, each varying independently. The platform comments, the (i) notes, the bout summary ("Coordination: participation ratio 1.3 (4 sites)"), the Tutorial, GUIDE, METHODS and README now use this wording instead of "shared" or "independent courses". Negative values in the bout summary use a typographic minus. A unit test covers the new comments.
- Demonstration refinements (manuscript v20). SmO2 time courses (bout plot, time course of the difference between muscles, Figure 6C) are drawn as the change from the first 5 s, so desaturation runs downwards; summary amounts stay as desaturation in percentage points. The TRIMP weighting follows each athlete's sex: sessions from the new sessions/sessions.csv (Case 1 resistance circuit and Case 3 concurrent circuit, women; Case 2 concurrent session, man), tests from the warm-up power fixed by the protocol (75 W men, 50 W women; new test_sex), tasks weighting for men (sex not recorded). Sex and maximal HR are no longer inputs: they are shown as fixed settings of the demonstration. Session names now say the content (resistance circuit, concurrent session, concurrent circuit). The Tutorial is the last tab and the opening page (Tests) links to it. Every indicator has a round (i) button that opens a note on what it is and how to read it (R/es_info.R), in the conventional column, in the systems column ("What the systems view adds") and on the cards shown only with the systems view. Visual layer refreshed with the same palette. Session TRIMP values change with the weighting (Case 1 and Case 3 now use the weighting for women).
- Manuscript v19 aligned with the demonstration. Figure 7 has three panels (the invented pulse trains, the three sessions with their readings, the accumulation of TRIMP with a reading note); Figure 8 is one panel with the sets grouped by exercise in session order and the sets of one exercise joined, so the paired sets of Cases 2 and 3 no longer appear interleaved in time. Supplementary Figures S1-S3 are screenshots of the demonstration (tools/capture_v19.py). The periods-from-HR analysis (study_autoperiods.R) was moved to archive/ because the demonstration reads only files with marked phases; the function stays in the package. extract_numbers_v80.R adds the task timing, coordination, TRIMP and flagged-bout keys.
- Educational demonstration (interface only). The Tutorial is the opening page: what the conventional summary and the systems view each answer, six properties of the systems view, six worked cases that open the right page and selection with the systems view on, the order demonstration and a rewritten guide to the indicators. The Learn page, the Data page, CSV uploads and templates, task-file uploads and the XLSX export were removed: the platform reads only the project database. Each page opens with an explanation of both views and each plot has a note on how to read it. The switches are now labelled "Systems view: how the response is organised".
- Tasks: TRIMP of each bout (HR reserve from each person's own bouts, weighting for men or women). The systems view, designed for series of 60-120 s, now reads distribution (spread, asymmetry), timing (spread of the half-response times of heart and sites, diamonds in the bout plot), coordination (participation ratio of the correlations between the sites' time courses) and stability (HR change in the last 30 s); all are offered in Compare variations. Sites whose SmO2 changes by 20 percentage points or more in one second are flagged (30 of 461 bouts) and not removed.
- Sessions: a card "How was the load organised in time?" shows the load pulses, the gaps between them (burstiness), their distribution over five parts (spread) and the cumulative TRIMP against time (evenness), with what each value means. Evenness added to Compare sessions.
- Marker traces in the load plots no longer inherit the line of the plot (a straight line was drawn between load pulses).
- Browser version: tools/build_shinylive.R builds a Shinylive (webR) site of the same interface and data, and .github/workflows/shinylive.yaml publishes it on GitHub Pages. inst/app/app.R sources the copied R/ files when no package is installed, and the test export falls back to CSV when writexl is not available.
- Distribution as an R package (same platform, same results). The source folder is now a standard R package: DESCRIPTION, NAMESPACE, functions in R/, the interface in inst/app/, the project database in inst/extdata/project/ and help pages in man/. Install with remotes::install_local() and start with ExerciseSignal::run_app(); shiny::runApp(".") still works from the source folder. R CMD check passes with one NOTE (installed size, from the project database). Cached analyses ship with the package and new ones are written to the user's cache folder. The headless interface test passes from the installed package, outside the source folder.
- Name clash removed: es_phase.R and es_core.R both defined phase_kind(); the session version (now session_phase_kind) replaced the kinetic version whenever both files were loaded, as in the interface. The built-in tests, tasks and sessions were not affected (their cached analyses are identical), but uploaded tests with phase labels could have been fitted with the wrong kinetic model.
- Non-ASCII characters in strings of R/ written as \uXXXX escapes (identical at run time). Analyses of earlier development versions, the ACTES extract and superseded scripts moved to archive/. renv.lock regenerated with every package used (writexl, readxl and ggrepel were missing).
- Correction (manuscript v18.1): the 80% validity rule of the time course of the difference between muscles now counts the seconds that each window should contain, not only the seconds present in the file, as the method states. Four bouts that end inside the late window are no longer eligible (337 to 333 across 35 variations; Bulgarian lunge, knuckle and Terra-Core push-ups, wall squat); the median absolute change between windows goes from 6.5 to 6.2 pp and the count of variations changing by less than 10 pp stays at 26 of 35. A unit test with a file that ends inside the late window was added.
- Learn: the recovery case links to the Tutorial demonstration of sample entropy and tolerance.
- Submission version: the Tasks page has its own switch (Explore the pattern behind the summary). Off, it shows the conventional readings (HR start, peak, rise and time to half the rise; desaturation per site; medians by variation). On, it adds the spread of peak desaturation, left–right asymmetry, HR change in the last 30 s, agreement between people (Kendall's W with the ranks) and the time course of the difference between muscles.
- Removed from the interface because the manuscript does not explain them: Model details on the Tests page (averages and peaks, response-to-power table, residual plot; the same values remain in the XLSX export), the residual plot in Compare tests, the 180 s moving windows and the Blocks table on the Sessions page (blocks remain on the Data page). Unused functions removed from R/ (multifractal and spectral helpers, old zone, longitudinal and recovery plots).
- Tasks: time course of the difference between muscles (early and late windows, 80% validity rule; task_site_course and a card on the Tasks page); the standing period at the start of the lunge files removed (tasks/families.csv); spread relabelled as spread of peak desaturation; first choice shown beside Kendall's W; HR change over the last 30 s only for bouts of at least 30 s.
- Sessions: sensitivity of TRIMP (weighting, maximal HR) and of the load pulses (thresholds) in analysis/study_sessions_sensitivity.R.
- reproduce_all.R now runs every study (tasks, periods found from HR, sensitivity); checked from a copy without derived results.
- Tasks: a third kind of record, short bouts of exercise families and their variations (R/es_task.R, R/es_task_views.R, Tasks page, 461 de-identified bouts in data/project/tasks, tests/testthat/test-task.R).
- TRIMP weighting for men (default) or women; TRIMP of the incremental test replaces the heart-rate zones.
- Sessions without a phase column: baseline, bouts and recovery found from heart rate (auto_phases).
- Fractal dimension removed from the interface (it restated DFA α1).
- Case 1: the first-round chest press relabelled bench press, as performed.
- Internal load of exercise sessions: Banister's training impulse (TRIMP; maximal HR entered or session peak) paired with its temporal organisation (load pulses per 10 min, burstiness, spread of pulses, evenness of TRIMP); new R/es_load.R, Sessions card and summary row, Compare sessions rows, unit tests (tests/testthat/test-load.R), Figure 6 of the manuscript.
- "Training sessions" renamed "exercise sessions"; the Guide page renamed Tutorial (interactive demonstration and user guide).
- Repeated sets described as nominally repeated exercises; the perturbation point described as a retrospective identification (first repetition reaching +0.20 with the median of the remaining repetitions also at or above +0.20).
- Cross-sample entropy described as the repeatability of the recorded response (shared short patterns), not of the stimulus.
- RR sampled at 1 Hz: the 0.75 DFA reference of beat-to-beat work is no longer offered as approximate.

## Development build 8.2.0

- Load, response and recovery of each repeated set: cardiac cost, return level, SmO2 desaturation, cost index against the first repetition of the same exercise, perturbation point (index ≥ 0.20 sustained; sensitivity 0.10/0.30) and RR lag-1 autocorrelation, SD and sample entropy before and after it (Sessions card, summary row, Compare sessions table).
- Repeatability of the stimulus: cross-sample entropy of each repeated set against the first repetition (xsampen_report).
- Sample entropy shown as such everywhere (window table, summary, compare plot, moving windows), with continuation = exp(−SampEn) as its translation.
- Learn page: third worked case (repeated sets) and button.
- Project database moved to data/project/ and distributed openly; participant codes removed from _qc.csv.
- New analyses and figures: study_sessions.R (repetitions, cost point), extract_numbers_v80.R (sP, sO keys), make_figures_v82.R (Figures 1, 6, 7, S5), tools/capture_v82.py; unit tests for cross-SampEn and the cost point.

## Development build 8.1.0

- Teaching edition: Learn page with worked cases (www/lesson-fragment.html), START_HERE.html and COMEÇAR_AQUI.html; question-style headings; pattern layer off by default.

## Development build 8.0.0

- Simplified to two kinds of record: Tests (HEALTH-UNORTE II incremental tests, with power) and Sessions (training sessions without an external load). Tasks, the simulated football collections and the ACTES excerpts were removed from the app (code kept in legacy/).
- Start on Data: choose Tests or Sessions, then the project database or a CSV file. Navigation: Data, Tests, Sessions, Guide. The subtitle "Responses to exercise load" was removed.
- New R/es_phase.R: sessions read by phase; conventional summary of recorded signals only; fixed 300 s windows and 180 s moving windows; RR artefact filter with the share interpolated; descriptive comments for entropy, DFA and fractal dimension.
- Higuchi fractal dimension (kmax 8) added to the core readings of tests and sessions, as a check on DFA.
- Session windows report similar continuation at the common tolerance and at 0.2 SD of the window (size removed).
- Summary rows hidden for signals not recorded; complexity cells hidden when they cannot be computed (e.g. pacing on an imposed ramp).
- plotly 4.10: shapes set on the built figure (subplot dropped layout shapes, so exercise shading did not show).
- New analyses: study_hu2_tol.R, study_sessions.R, extract_numbers_v80.R, make_figures_v80.R; new tests: test-phase.R and the rewritten headless test.

## v7.0.0 (manuscript v9.0; the order of the response)

- **Records of three kinds.** Data and Compare sessions select tests, tasks or sessions before the athlete or
  collection; uploads are labelled by kind.
- **Three questions on the Session page**, each linked to its evidence: did the magnitude change, did the response
  follow the load, did the order change. "What would confirm it" follows them.
- **SampEn at a stated tolerance.** The whole-stretch readings add sample entropy (m = 2) of the residual, shown as
  similar continuation (A/B = exp(−SampEn)) with the tolerance in bpm, the counts A and B and the length; "n/a",
  never 0, when fewer than 10 pairs match (`sampen_report`). Compare sessions uses one tolerance for every record:
  the first record's for two, the reference records' for three or more (`common_tol`, `cont_at`); the trend adds the
  indicator and states the tolerance.
- **Guide: "Keep the values, change the order".** Five orderings of the same 181 values (`R/es_teach.R`), a movable
  template showing the matches at two and three points, and the readings on request.
- **Study O** (`analysis/study_order.R`): one realisation and 200 replicates of the orderings, an inverse contrast with
  a matching rule fixed in advance, and SampEn of raw and residual HR in the complete ACTES tests with own and common
  tolerance. Figures 1, 2, 3, 5 and 7 (`make_figures_v70.R`); the full small-sided-game and training figures moved to
  the supplement.
- METHODS.md corrected: the 180 s windows use six DFA box sizes (4, 5, 7, 9, 12, 16 s), not eight.
- Unit tests for the orderings, `sampen_report` (including agreement with an independent template-by-template count)
  and the common tolerance; the headless test covers the three kinds of record and the Guide demonstration.

## v6.9.0 (manuscript v8.0; training sessions and small-sided games)

- **External load: power or PlayerLoad.** `read_session` accepts `playerload` (AU per second, or the cumulative
  export, differenced when the column never decreases and exceeds 20 AU) when there is no power column, converts it
  to AU/min and stores the kind of load (`LOAD_TYPES`, `load_info`, `load_lab`). Every label, table, takeaway and
  axis follows the load ("HR per AU/min", "PlayerLoad (AU/min)"). Segmentation for PlayerLoad uses a centred 31 s
  running mean, one isodata level, bouts of at least 60 s and recoveries of at least 45 s, and a contrast of max(3
  AU/min, 20%); power is unchanged. The residual review threshold and the pacing reading apply to power only.
- **Simulated football replaces the simulated cycling collections in the app** (`R/es_team.R`). *Small-sided games:
  10 tasks* (4 × 4 min, 2 min rest; number of players, area per player and rules varied against 4v4 on 75 m² per
  player) and *Training sessions: 10 days* (drill blocks by day of the microcycle; fatigue scenario from session 7).
  HR is generated with a model that differs from the analysis model (two time scales, soft ceiling, non-locomotor
  demand, fractional Gaussian noise); the mechanisms are labelled literature or assumption. The didactic cycling
  cases and the simulated athlete remain in `R/es_signal.R` for the verification studies.
- **Compare sessions, three or more:** a table of conventional averages and the HR:load ratio beside the model gain,
  recovery and residual readings; the ratio is added to the trend indicators. Comparability note for different kinds
  of load and for collections whose content differs by design.
- **Study T** (`analysis/study_team.R`): 12 players × 10 tasks (paired) and 30 players × 10 training sessions in three
  scenarios; conventional readings (HR in play, time above 85% HRmax, Edwards TRIMP, HR:PL and TRIMP:PL ratios, HR at
  the end of the warm-up) against systems readings. Main result: the systems readings separated intensity from cost
  per unit of PlayerLoad, the course within a task and HR not explained by PlayerLoad; a TRIMP:PL ratio detected change
  across sessions best, and the recovery time constant told which component changed. Figures 4 and 5
  (`make_figures_v69.R`); the former Figure 4 (Study D) moved to the supplement as Figure S6; the simulated-athlete
  figure was removed.
- Tests: unit tests for the PlayerLoad reader (per second, cumulative, precedence of power), segmentation of every
  task and recovery of the 40 m² cost (PASS 273 expectations in total); the headless app test covers both football collections,
  all ten tasks as a table and a cumulative-PlayerLoad upload (test: 2210 outputs). Screenshots: `tools/capture_v69.py`.

## v6.8.0 (manuscript v7.0; editorial review)

- **Bug fix that changes reported numbers.** `read_session` extrapolated each signal with its last valid value up to
  the end of the session (`approx(rule = 2)`). In 14 of the 18 laboratory tests the HR and SmO2 exports ended 13–114 s
  before the end of the session, so the recovery after cessation contained a flat, invented tail. Signals are now
  left empty before the first and after the last valid sample (unit test added). Study R was rerun: HR recovery is now
  identified in 7 of 18 tests (15 before), the median SmO2 delay is 9 s (7 before) and the median residual HR-SmO2
  coupling at 32 s is 0.00 (0.05 before). Simulated sessions and the ACTES analyses were not affected.
- **Statistics.** Paired contrasts count identical estimates separately; the sign test uses untied pairs only, and
  with fewer than six untied pairs only counts are reported (the earlier "p" for the HR delay contrast, 17 ties and
  one increase, was wrong). Extraction no longer equates "not lower" with "tied".
- **Public reproduction.** Number extraction reads only public aggregates (`results/studyR_meta.csv`,
  `studyR_film_bins.csv`, per-test summaries); no file in `data_private/` is needed to regenerate the numbers.
- **Interface reorganised around one page per question.** Session: data-quality strip, conventional summary, switch
  "Add systems analysis", three plain answers (load reached, after accounting for the load, what would confirm it),
  timeline with the response predicted from power, recovery, within-session dynamics, coupling; model details,
  recoveries and zones on demand; loops removed. Longitudinal and Compare merged into **Compare sessions** (two
  sessions: side by side; three or more: trend against chosen reference sessions; comparability note). The word
  "film" is gone from the interface, export and guide.
- **Optional RR intervals** (`rr_ms`, one row per beat): kept beat by beat, cleaned, and their DFA α1 (4–16 beats)
  drawn beside the 1 Hz residuals; every α1 label names its signal and scale. The local laboratory tests load their RR
  intervals.
- **Sensitivity analysis.** α1 of RR intervals with box sizes matched in duration to 4–16 s (Studies N and R).
- Example test of Figure 2 chosen by a stated rule (recorded and residual HR-SmO2 coupling closest to the group
  medians): laboratory test 10. GUIDE rewritten for practitioners; technical specification moved to `METHODS.md`.
- Headless app test extended: conventional reading only, a trend, a non-comparable pair, and four uploads (with and
  without SmO2, a 5 min session, a file with RR intervals).

## v6.7.0 (manuscript v6.0; simplification around one idea: a film rather than a snapshot)

- **Film view replaces Complexity.** Two numbers for what the load does not explain, its SD and DFA α1 (4–16 s), in
  3 min windows on one time axis with power, and over the longest continuous stretch; HR-SmO2 ρDCCA recorded and
  beyond the load. Removed from the interface: DFA α2, sample and multiscale entropy, multifractal width, permutation
  entropy and statistical complexity, recurrence determinism, cross-sample entropy and the IAAFT surrogate comparison
  (imprecise or redundant at session length; manuscript Table S8). They remain available to the verification scripts
  through `analyse_complexity(full = TRUE)`.
- **Compare** shows the two HR films on one time axis instead of a multiscale-entropy overlay. **Longitudinal** has 12
  indicators in three groups. The Session table reports the SmO2 delay and the film values; the surrogate sentence
  and the multiscale profile were removed from the session analysis (cache version 6.7.0).
- **Study N run** on the complete ACTES database (v1.0.0), with the film along each test; Study R extended with the
  residual SD and the SmO2 residual in the same windows. New Figure 6 (`analysis/make_figures_v67.R`), Figure 1
  redrawn, Figure 7 with three panels, interface recaptured (`tools/capture_v67.py`). GUIDE rewritten.
- Number extraction: Study N keys, film keys, redundancy evidence (sX, Table S8) and Table 2 limited to the
  retained measures.

## v6.6.0 (manuscript v5.1; second external review)

- **SmO2 delay estimated by default** (`ES_SIG_RULES$model_delays_smo2 = seq(0, 20, 2)`); the Session view reports
  it. The HR delay stays 0 by default (`model_delays`). Simulation studies fix the SmO2 delay at 0 because
  simulated SmO2 has none. Unit test added.
- Study R extended: SmO2 results with the delay, comparison of DFA alpha1 of 1 Hz HR with alpha1 of beat-to-beat
  RR intervals on the same 120 s windows (RR files rebuilt from the chest-strap exports; Figure S8), and a
  derivative-regression benchmark following doremi (re-implemented from its documentation).
- Study F supplement (`analysis/study_complexity_dcca.R`): replicate SD of the residual HR-SmO2 rhoDCCA at 16, 32
  and 64 s, on full residuals and on 900 s.
- Figure 1 shows the residual feeding the temporal readings; Figure 2 recaptured at 2.5x with clearer labels
  ("session mean", "bpm SD not explained by load", SmO2 delay); Figure 7 with panel letters and visible reference
  limits. Confidence intervals in square brackets; Table 2 column "Simulated MDC". Supplementary tables
  renumbered in order of appearance.

## v6.5.0 (manuscript v5.0; reframed around exercise prescription)

- **Real incremental tests with SmO2 (Study R, `analysis/study_hu2.R`).** 18 HEALTH-UNORTE II incremental cycling
  tests rebuilt as whole sessions (seated rest, warm-up, ramp, 180 s after cessation) by `analysis/hu2_build_sessions.R`
  from the device files. Power models for HR and SmO2, recovery kinetics, load-removal controls for both signals,
  HR-SmO2 coupling before and after removing the load, and the response predicted at 70% of peak power.
- The app loads these tests as "Real tests: HEALTH-UNORTE II incremental (local)" when `data_private/hu2` is present.
  They are health-related participant data and are excluded from the public archive (`data_private/README.md`).
- New Figure 3 (`analysis/make_figures_v65.R`). Study D number extraction fixed (labels had changed in the figure
  script and three AUC values were printed empty in manuscript v4.3); the document builder now refuses empty or
  non-finite values.
- Manuscript v5.0: framed around the prescription questions a physiologist asks (Table 1), with the validation
  studies kept and the real-data results added.

## v6.4.0 (manuscript v4.3; revision after external review)

- **Optional delay in the power model** (`ES_SIG_RULES$model_delays`, default 0): with `seq(0, 20, 2)` the model
  is fitted to delayed power and the delay with the smallest residual sum of squares is kept. The default leaves
  every reported number unchanged. Unit test added.
- **Study L extended** (`analysis/study_controls.R`, `analysis/controls_lib.R`): smoothness-priors detrending
  (Tarvainen et al. 2002; lambda 100 to 3000, sparse solve via `Matrix`), DFA-1 on the same 6-16 s boxes as DFA-2,
  power shifted within each continuous segment as well as over the whole record, an extended power model
  (power-dependent gain and post-exercise equilibrium, after Mongin et al. 2020) and the power model with an
  estimated dead time.
- **Study M** (`analysis/study_misspec.R`): robustness to misspecification. Seven generating mechanisms (matched,
  recovery slowing, drift, 10 s dead time, saturating gain, two time scales, combined), 30 sessions each. Only the
  dead time biases residual alpha1 materially, and the delay term removes the bias.
- **Study N** (`analysis/study_actes_full.R`): controls on the complete ACTES records and on RR intervals, with an
  artificial gap against a continuous ground truth. Verified on synthetic beat data; to be run by hand on the
  PhysioNet download (not reachable from the analysis environment).
- Manuscript: explicit model equations, full algorithmic specification (Supplementary S7, Table S13), Table 1
  corrected, Mongin et al., smoothness priors, dynamical DFA, GoldenCheetah and cycleRtools cited, figures
  renumbered in citation order (files keep their names: Figure 3 is `Figure4_conditions.png`, Figure 4 is
  `Figure3_mechanism.png`), Figure 5B title states a contrast between segment types, crossbars defined as means.
- Figure 1 marks required and optional inputs and names the six views; Figure 2 recaptured at a wider viewport with shorter legend labels for the model traces.

## v6.3.0 (manuscript v4.2)

- **Study L** (`analysis/study_controls.R`): controls for the load adjustment. On each continuous ACTES segment
  (low-intensity start, n = 18; exhaustion and recovery, n = 16) and on 30 simulated sessions: adjustment for
  circularly shifted power (negative control), DFA-2 on raw HR (scales 6-16 s), gap-aware DFA on joined residuals,
  sample entropy with a fixed absolute tolerance, and paired Hodges-Lehmann differences with Wilcoxon 95% CI and
  sign tests. Findings: the fall in alpha1 is specific to correctly timed power and is much larger in the
  exhaustion and recovery segment; DFA-2 is not a substitute for a load model; the recording seam changes alpha1
  little; the rise in sample entropy after adjustment is a tolerance artefact.
- Study K reinterpreted: its "continuous span" was the start of the test in 11 tests and the end in 7; Study L
  analyses the two segments separately.
- **Guide restored** as a full step-by-step manual (`GUIDE.md` rendered to `www/guide.html`, no extra package),
  updated for the 6.2 layout and the Study L findings; a unit test checks that the HTML carries every part.
- Complexity readings now state the sample-entropy tolerance rule and the simulated repeatability of alpha1.
- Session cache keyed by an explicit `MODEL_VERSION` and written when rebuilt.
- Every manuscript number now comes from `results/numbers.json` (Studies K and L and the test counts were
  missing in 6.2). New figures: `make_figures_v63.R` (Figures 3 and 5), `tools/capture_v63.py` and
  `tools/compose_figure2_v63.py` (Figure 2 with panels).
- Unit tests 220 PASS (59 blocks); headless test 1332 renders, 0 errors (36 surrogate panels wait for a button).

## v6.2.0

- Starts on Session, with a prominent recovery plot and technical sections on demand.
- Renders the Guide using native HTML tags in Shiny.
- Uses continuous signal spans with explicit MSE support and aligned, continuous coupling.
- Compares HR MSE on common scales and fixes the longitudinal reference to selected earlier sessions.
- Adds the ACTES continuity and model sensitivity analysis and updated manuscript figures.
- Stops the reproduce script when the unit tests fail.

# Changes

## 6.1.0 (manuscript v4.0)

Real recordings, a user manual, and an honest surrogate flag.
- **Real sessions built in**: the 18 ACTES graded tests (PhysioNet; HR and power, no SmO2) run through the
  full pipeline. Missing signals are reported as "not recorded" and every panel that needs them says so;
  HRmax is the test peak. Gaps: power is interpolated for segmentation and the load model only, gap seconds
  never count as work, fitted values are not drawn there, and series joined across a gap are not compared
  with surrogates.
- **Guide view** (`GUIDE.md`, replaces `METHOD.md`): step-by-step manual (preparing the file and device exports,
  adding athletes and sessions, checking segmentation, reading each panel, following an athlete, comparing,
  exporting), a minimum complex-systems toolkit for exercise scientists, technical reference and limits.
- **Surrogate wording corrected**: the Complexity view no longer says that a session without flags is
  "carried by linear correlations". Study I showed that the |z| >= 3 flag (19 IAAFT surrogates) fires in
  1-2% of linear sessions per measure, 10% for any of seven measures, and about as often (7%) when a
  nonlinear component is present. The caption and the Guide now say that grey does not mean linear.
- **New analyses**: Study G (`study_real_longitudinal.R`, ACTES through the full pipeline; between-person
  SD against replicate SD at 550 s), Study H (simulated athlete), Study I (`study_surrogate_z.R`), Study J
  (`study_load_confound.R`, raw HR against load-adjusted HR), short-series precision
  (`study_complexity_short.R`), new figures (`make_figures_v6.R`, `tools/compose_figures_v6.py`), and a
  v6 screenshot script (`tools/interface_screenshots.py`).
- "1 bouts" fixed. Unit tests 214 PASS; headless test 1296 renders (36 outputs x 36 sessions), 0 errors.

## 6.0.0

The complexity of the signals becomes the centre of the platform, and sessions can be followed over time.
- **Complexity view** (new): for load-adjusted HR and SmO2 and within-bout power, DFA α1 (4-16 s) and α2
  (16-64 s), multifractal width (MFDFA), sample entropy, MSE complexity index, permutation entropy and
  Jensen-Shannon statistical complexity (Bandt-Pompe order 4), recurrence determinism; each compared with
  19 IAAFT surrogates (z). Complexity-entropy plane with reference processes; multifractal spectrum against
  its shuffled version; DFA α1 and SampEn in 3-min sliding windows; ρDCCA between HR and SmO2 across
  8-128 s, raw and beyond the load; cross-SampEn; plain-language reading of each measure. New module
  `R/es_complexity.R`.
- **Longitudinal view** (new): several sessions per athlete (multi-file upload, date from file name);
  every indicator session by session against the athlete's mean ± SD, and a heatmap of z-scores within
  athlete. A simulated athlete with ten sessions (six of adaptation, four of accumulating overload) is built in.
- **Averages**: mean ± SD everywhere (session, work, bouts); time in HR zones (% HRmax, <50% and Z1-Z5) for the
  session and for work bouts, with HRmax per athlete (or session peak, flagged).
- **Study F** (`analysis/study_complexity.R`): replicate precision of each complexity measure on 1 Hz
  sessions; "change worth noticing" shown in the Complexity view. Multifractal width, statistical
  complexity and ρDCCA beyond load were imprecise at session length and are flagged as such.
- Method text moved to `METHOD.md`. Unit tests 214 PASS; headless test 648 renders, 0 errors.

## 5.2.0 (manuscript v3.2)

- Fixed: version 5.1 did not start in R. `app.R` used `SmO₂` (subscript 2) as an unquoted list
  name in `plot_mse()`, which R cannot parse; names are now quoted ASCII ("SmO2").
- Session view reads the session twice: a four-row panel (work, heart, muscle oxygen, perception)
  sets what the averages say beside what the signals add, highlighted where an exploratory
  reporting threshold is crossed. Replaces the 5.1 KPI cards, which showed mostly averages.
- New plots: every HR recovery and every SmO2 reoxygenation overlaid, aligned at onset and shaded
  from the first to the last bout; HR against SmO2, one loop per bout. Compare view shows the HR
  recovery overlays of both sessions.
- Kept from 5.1: patterns to review, timeline, expandable bout, model and MSE sections.
- Headless test now passes (224 renders, 0 errors); unit tests 194 PASS.

## 5.1.0 (manuscript v3.1)

- Session view opens with four sports-science response domains: work delivered, cardiac response,
  muscle oxygen response and perceived effort; adds up to three descriptive observations.
- Keeps the timeline visible and moves detailed metrics into expandable sections.
- Adds an exploratory MSE profile for load-adjusted HR and SmO2 fluctuations, with scale support
  displayed and no aggregate complexity score or interpretation threshold.
- Wording distinguishes observed response patterns from fatigue, strain or diagnosis; surrogate
  non-rejection is explicitly not treated as evidence of linearity.
- Dashboard observations, thresholds and MSE profile remain unvalidated in real training sessions.

## 5.0.0 (manuscript v3.0)

Reoriented. ExerciseSignal now shows what heart rate, SmO2 and power add to the usual session
averages; the State-Perturbation-Trajectory framing and the decision engine were removed from the
interface and the manuscript (kept in `legacy/` and in `R/es_core.R`).
- Input: CSV with time, HR, SmO2, power and one sRPE value; aliases matched; 1 Hz grid; gaps > 3 s left empty.
- Automatic work/recovery segmentation from power (running median, two-level isodata threshold,
  minimum run lengths).
- Traditional view: session and bout means, peaks, end-of-recovery values, sRPE load.
- Signal view: mono-exponential kinetics per bout with profile-interval identifiability and trend
  across bouts; first-order load-response model with asymmetric time constants for HR and SmO2 and
  decoupling across the session; residual DFA, SampEn, PE with an IAAFT test; within-bout pacing;
  HR-SmO2 residual cross-correlation; sRPE contrast.
- Side-by-side statements (averages vs signals); Compare view; XLSX export; CSV template.
- Six simulated didactic cases (three with the same means as the reference).
- New verification: Studies A (segmentation), B (parameter recovery), C (surrogate test), D
  (conditions against reference sessions), E (real HR, ACTES). Study 1 carried over.
- New interface (`app.R`); version 4 interface in `legacy/app_v4_prototype_interface.R`.

## 4.0.0 (manuscript v2.1)

Interface rebuilt on the HEALTH-UNORTE II prototype architecture (preferred by the project team for
the proof of concept); the computational core and all study results are unchanged.
- Prototype estimators (SampEn, PE, DFA, RQA DET, MFDFA, MSE) now call `R/es_core.R`; the core is
  loaded in its own environment (`ES`) to avoid name clashes with the prototype generators.
- Recovery tau and HRR60 shown anywhere in the interface come from the core (`es_kin()`); the
  prototype's absolute tau bands (45/90 s) were removed because they do not transfer across protocols.
- New "verified core" card in Processing (kinetics plus per-phase residual structure against 39
  surrogates, load checks, n/a states); boot-time cache `data/es_temporal_boot.rds`.
- Evidence engine with abstention in Prescription, with safety screen and research mode; SPT scores
  and the AI second opinion are labelled as descriptive context.
- Group summary flags athletes by their own evidence-engine decision instead of DFA < 0.70 or
  tau > 90 s; monitoring advice no longer cites DFA-alpha1 thresholds (derived from RR intervals,
  not 1 Hz HR).
- Simulated cases: end-of-exercise RPE follows relative load (the prototype ended every session near
  9.5); bi-exponential HR recovery (HRR60 in the physiological range); no overshoot of peak HR;
  simulated earlier sessions per case (`CASE_HISTORY`), specified to represent each narrative.
- Fixed prototype defects: missing DFA_alpha column in the warehouse table; HR at 60 s of recovery
  read inside the exercise block; hidden download anchors placed as navigation children; case
  selection reset when the case list re-rendered.
- Palette: light backgrounds, magenta accent, greens replaced by steel blue.

## 3.6.0 (manuscript v1.2)

Consolidation after two pre-submission reports; no new studies, results unchanged
(Studies 4, 4b, 4c and the ACTES demonstration were rerun and are identical).
- Interface state of a phase uses the Monte Carlo p (p <= 0.05), as in the paper, not |z| >= 2
  (`temporal_zone()` in the core, tested); z is shown as a standardized distance only.
- Surrogate validity is also required per metric (`n_metric_valid`); p uses the valid surrogates.
- Load provenance comes only from the data (`load_protocol` column): the per-phase interface
  declaration was removed, so display and decision engine use one source.
- Decision engine: explicit phase labels required (no default split at 180 s); other phases may
  precede the bout or follow the recovery but not separate them (exercise-rest-exercise-recovery is
  refused); recovery identifiability uses the same function as the temporal analysis.
- AR(1) covariance accepted only if positive definite and reasonably conditioned.
- `analysis/actes_verify_from_original.R` checks SHA-256, keys, missing pattern, HR with the same
  rounding rule and power.
- ACTES demonstration: a phase counts as tested only if its p could be computed.
- Figure 2 reduced to two panels; Figure 8C uses the rise in heart rate (bpm).

## 3.5.0 (manuscript v1.1)

Responds to the final pre-submission audit of manuscript v1. Covered by `tests/testthat`
(see `results/unit_test_log.txt`), `tests/test_app.R` (all outputs under the three
decompositions) and the rerun studies.

**Corrections**
- AR(1) pipeline: identifiability was evaluated on the OLS fit that starts the AR(1) step. It is
  now evaluated on the final AR(1) parameters, with an approximate covariance from the numerical
  Hessian of the conditional sum of squares (Cov ~ 2 s^2 H^-1); an AR(1) coefficient at its
  search bound also fails. When the AR(1) refit fails for every candidate the OLS trend is
  returned with an explicit flag (`ar1_fallback`) and the phase is descriptive only.
- Surrogate refits: a failed refit (or an AR(1) refit that falls back to OLS) is excluded and
  counted (`n_surr_valid`), no longer replaced by a spline decomposition; at least 90% of the
  refits must succeed for a test. Non-identifiable refits are kept (dropping them would condition
  the null on a property of the surrogate).
- Study 3d: equal Monte Carlo resolution (B = 99) for all pipelines; explicit denominators
  (coverage; false positives among tested and among all phases; size-adjusted sensitivity among
  tested and among all phases).
- Study 5 stops when a replication fails instead of dropping it.
- ACTES extract: power-step times of subject 18 stored to 0.001 s (see `data/actes/README.md`).

**Load provenance per phase** (replaces the global "assert constant load" switch): no change
detected; change detected; protocol-defined constant load (declared per phase in the interface or
by a `load_protocol` column; tested, reported as not measured); insufficient power coverage;
not assessable. A declaration never overrides a measured change.

**Decision engine**: `phase_kind()` types "main" as an on-transient; the engine requires one
contiguous exercise bout followed by its recovery and an end-of-exercise RPE recorded in the
last 30 s of exercise. PROGRESS is worded "No adverse deviation detected relative to the
personal reference; progression may be considered by the practitioner"; a permanent banner
states research use only.

**Reproducibility**: `tools/actes_full_check.js` (JavaScript port), extended full check (power,
timestamps, missing pattern), ACTES integration test (`tests/testthat/test-actes.R`),
`reproduce_figures.R` (level 2), stray user-upload `.rds` files removed, README with intended
and non-intended use.

## 3.4.0 (manuscript v1)

Responds to the external evaluation of Draft 06. Covered by `tests/testthat` (31 blocks,
93 expectations), `tests/test_app.R` (263 outputs) and the rerun studies.

**Inference only where the decomposition can support it**
- `trend_phase()` returns an identifiability check (`.kin_ident()`): a time-constant parameter
  within 0.5% of its search range from a bound, a relative SE above 0.5 for tau (or for tau1 and
  tau2 = tau1 + d of the bi-exponential, delta method), or no estimable SE makes the fit not
  identifiable.
- `prepare_residual()` now has three levels of eligibility: descriptive (`ok`), inferential
  (`inferential`: identifiable kinetic fit of the designated model, no spline fallback after a
  failed kinetic fit, load stability assessed) and decision (`temporal_value()` requires
  inferential eligibility). `temporal_information()` returns raw and residual metrics for
  descriptive-only phases but no z or p, with `descriptive`/`inferential` columns.
- Load status labels: "no change detected", "change detected", "not assessable"; power must cover
  at least 90% of the phase (`load_coverage` reported). `require_load = FALSE` (interface: "assert
  constant load when power is not recorded") records a user assertion.
- Decision engine: phase roles by explicit labels (`phase_role()`, `ES_EX_LABELS`,
  `ES_REC_LABELS`); "rest" is no longer treated as recovery; sessions without both roles abstain.
- `param_surrogate()` and `nonlinear_test()` (three linear nulls) moved into the core.

**Interface**
- Decomposition selector (mono-exponential default, OLS-AICc, AR(1)-AICc) used by every temporal
  display; the research-mode flag keeps the prespecified model.
- "Information beyond magnitude" renamed "Residual temporal structure (conditional on the fitted
  model)"; new state "descriptive only"; load status with power coverage; two-sided p formula in
  the Method card.

**Analyses**: Studies 1, 2, 2b, 3, 3d, 3e, 4, 4b and the ACTES demonstration rerun (Study 1 reproduced its v3.3 summary exactly). Studies 3b, 3c, 3f, 4c, 5 and 5b were not rerun: they call `trend_phase()`, `detect_load_changes()` with complete power, `session_features()` on exercise/recovery labels or no decomposition at all, whose outputs are unchanged by 3.4; `reproduce_all.R` reruns everything. Study 3d reports a
two-sided equal-rate comparison and the proportion tested. The demonstration adds the three
decompositions on the real tests, a model-free excursion, a paired bootstrap of the correlation
difference, and an interpolation check (`analysis/demo_interpolation_check.R`).

**ACTES extract**: full-file check by a JavaScript port of the reader (`analysis/actes_full_check.R`,
`data/actes/full_check_js.json`); one second (subject 6, recovery, 1012 s) corrected in the stored
extract and in `upload/ACTES_06.csv`; `analysis/actes_verify_from_original.R` runs the R reader on the
original file when available.

**Reproducibility**: complete `renv.lock` (96 packages, recursive dependencies; `tools/make_lockfile.R`);
`reproduce_all.R` stops at the first failing step, tests included; CI job restoring the lockfile.

## 3.3.0 (Draft 06)

Responds to the external evaluation of Draft 05. Every item was verified in the code first and
is covered by `tests/testthat` (25 blocks, 67 expectations), `tests/test_app.R` or a study.

**Corrections**
- Interface: the hidden `__sel__` phase that analysed a multi-phase selection as one series was
  removed. A selection within one phase keeps that phase's label; a selection spanning phases is
  declined ("temporal analysis is per phase").
- One eligibility filter (`eligible_history()`) for conventional, kinetic and temporal references;
  the Prescription view and Study 4 use it for every history display and z score.
- Safety screen with three states (no symptoms / symptoms / not recorded; default not recorded).
  Only an explicit "no" allows PROGRESS; otherwise PROGRESS becomes MAINTAIN with the reason.
- Phases are typed as on- or off-transients by `phase_kind()` from their labels, so the load check
  and the kinetic model apply to any label (e.g. "stage 1", "bout", "cool-down"), not only to
  "exercise"/"recovery". Phases with power always go through the load check; phases without power
  get `load_status = "unknown"` instead of being treated as stable.
- `detect_load_changes()`: smoothing window and minimum segment length in seconds (same result at
  1 and 5 Hz); a change must exceed 10% and 5 W.
- HRR60 is anchored at the end of the exercise phase (heart rate at cessation minus 60 s later),
  and is NA when no valid sample lies within 3 s of either instant.
- A missing standard error of a kinetic parameter now fails the identifiability check.
- Surrogates are re-interpolated with the observed missing-data mask (`regularize()` returns it).
- `.fit_ar1()` requires optimizer convergence; AR(1)-AICc candidates that fail are dropped by name.
- IAAFT returns iterations, convergence, spectral and ACF error; a spectrum-exact variant and a
  parametric rank-AR null were added for Study 5.

**New analyses**: Study 3d (independent seeds, equal false-positive comparison of decompositions),
3e (small load changes, coverage and conditional/unconditional false positives), 3f (separability
map T/tau), 4c (heterogeneity, partial pooling, external calibration on identical features; variance
components against the floors), 5 with three nulls, 5b (higher-order structure after
decomposition), and an empirical demonstration on PhysioNet ACTES (`R/es_actes.R`, `data/actes/`).

**Reproducibility**: `reproduce_all.R`, `renv.lock`, `results/sessionInfo.txt`; screenshots of every
view (Figure S1) generated from the running app.

## 3.2.0 (Draft 05)

Responds to the external evaluation of Draft 04. Each item was first verified in the code or
data; all are covered by `tests/testthat`, `tests/test_app.R` or the studies.

**Application (`app.R`)**
- Removed the local `mse_values()` inside the server, which overrode the core implementation
  (tolerance recomputed per scale, different support threshold). All MSE displays now use the core.
- Every temporal display (DFA log-log, MSE, recurrence plot, MFDFA spectrum and indicators,
  per-phase summary table, group residual entropy/DFA/MSE/spectra, decision-tab complexity map,
  recurrence plot and MSE) now takes its series from the core `prepare_residual()`: sampling
  check, load-change check and phase-wise decomposition, one phase at a time. Previously several
  modules dropped missing samples with `x[is.finite(x)]` and computed metrics on concatenated
  phases or on the raw signal. Ineligible phases show their quality-control reason. Magnitude
  descriptors (mean, SD, CV, peak, distributions) still drop missing samples, which is valid for
  order-free summaries.
- The decision-tab "recurrence" panel was a smoothed similarity matrix of a down-sampled raw
  signal; it is now a thresholded recurrence plot of the phase residual.
- Research-mode switch in the Prescription view; the temporal descriptor and its personal z are
  always reported in the decision reasons.

**Core (`R/es_core.R`)**
- `detect_load_changes()`: running-median smoothing and depth-2 binary segmentation of power;
  a relative change > 10% between segments of >= 20 s makes the exercise phase ineligible for
  temporal analysis ("phase segmentation required").
- `prepare_residual()` / `prepare_residuals()`: single entry point for temporal analysis.
- `trend_phase(model = "auto_ar1")`: AICc selection with AR(1) errors (conditional least squares).
- Default temporal decomposition `ES_TEMPORAL_MODEL = "mono"`, chosen by a rule fixed in the
  Study 3 script before it was run (`results/study3_choice.txt`).
- `session_qc()` shared by the current session and the history filter; `comparable_history()`
  now excludes QC-failed sessions and, without `protocol_id`, requires exercise duration and mean
  power within +-10% and recovery >= 60 s. New features `ex_duration`, `load_change`.
- `temporal_value()` / `temporal_flag()`: one definition of the research-mode temporal flag used
  by the app and by Study 4; error floor 0.11 = within-condition SD of residual DFA at N = 181.

**Studies**
- Study 2 re-run with the default (mono-exponential) pipeline; Study 2b: residual DFA/ACF1,
  model selection and tau_on spread under mono, OLS-AICc and AR(1)-AICc.
- Study 3: AR(1)-AICc pipeline, recorded power, load-change check, prespecified choice rule.
  Study 3b: model selection by residual H with and without true extra structure.
  Study 3c: detector operating characteristics on seeds independent of the calibration seeds.
- Study 4: shared temporal flag; stricter comparability; continuous scores saved; Study 4b
  equal-alarm comparison (10% habitual alarms) with athlete bootstrap.
- Study 5 (new): metrics against IAAFT surrogates for linear and higher-order processes.

## 3.1.0 (Draft 04)

Responds to the engineering checklist of the Draft 03 reproducibility companion. Every item
below is implemented and covered by `tests/testthat` or by the studies.

**Computational core (`R/es_core.R`)**
- Kinetic fits and trends are now aligned to the input rows (NA where samples are missing).
  In v3.0 the fitted vector was compacted before residualisation.
- Sampling check (`regularize`): phases are placed on their median sampling interval; gaps up to
  3 s are interpolated; longer gaps or >10% interpolated samples make the phase ineligible, with
  the reason reported. Duplicate timestamps are averaged.
- Phase-wise trend models with AICc selection (exercise: mono-exponential vs + linear drift;
  recovery: mono- vs bi-exponential). Decision features keep the mono-exponential definition.
- Surrogate test: surrogates are re-decomposed by the same pipeline ("refit" null); Monte Carlo
  p-value counts the observation with the surrogates; default B = 39. z is reported as an effect
  size. The display is labelled exploratory.
- Simple temporal baselines: residual lag-1 autocorrelation (ACF1, also shown in the app) and
  spectral slope.
- Decision engine: deviations counted by physiological domain (recovery, load response,
  perception); a single deviation with z >= 4 returns REDUCE; minimum history is checked per
  critical feature; recovery-fit identifiability (time constant at bound or relative SE > 0.5),
  plausible ranges and gaps > 3 s return ABSTAIN; histories are restricted to the same
  `protocol_id`; uploaded sessions need `session_date` to form a history; the HRR60 absolute
  screen is configurable and off by default; PROGRESS without recorded safety context carries an
  explicit instruction to confirm symptoms.

**Studies**
- Study 2 re-run with the v3.1 pipeline, refit null (B = 39), ACF1 and spectral slope, variance
  partition with interactions and within-cell variance, cell-stratified bootstrap AUCs and Wilson
  intervals (all in R, `analysis/extract_numbers.R`).
- New Study 3: misspecification and artefacts (bi-exponential recovery, drift, workload step,
  heteroscedasticity, quantization, missing samples, AR(1) residual), four decompositions.
- Study 4 (decision engine): population-norm and personal HRR60-only comparators; ablations
  (abstention, domains, error floors, research mode); 20-session histories; paired bootstrap.
- The Python secondary analysis of Draft 03 is superseded by the R pipeline.

**Release**
- MIT licence (copyright holders to confirm), `CITATION.cff`, `DEPENDENCIES.txt`,
  unit tests, headless app test, GitHub Actions workflow, archived test logs in `results/`.

## 3.0.0 (Draft 02)
Shared core; full-length estimators; kinetic decomposition and surrogate test; personal-reference
decision engine with abstention; Case/Group Analysis tabs.
