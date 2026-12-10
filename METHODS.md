# ExerciseSignal 1.0: methods in brief

| Component | What is computed | Function |
|---|---|---|
| Input, tests | time_s and power_w; hr_bpm, smo2_pct, srpe, rr_ms optional; 1 s grid, gaps over 3 s empty | read_session (R/es_signal.R) |
| Input, sessions | time_s and one of hr_bpm, rr_ms, smo2_*; phase, segment_id, thb_* optional; RR outside 250–2000 ms removed, RR more than 20% from the running median (11 samples) interpolated | read_phase_session (R/es_phase.R) |
| Load model (tests) | m(t) = b0 + G·y(t), asymmetric first-order filter (τ_up, τ_down), delay 0–20 s for SmO2; first 180 s excluded | load_model (R/es_signal.R) |
| Recovery (tests) | mono-exponential after cessation, reported when the 95% profile interval is closed and below three time constants | bout_kinetics (R/es_signal.R) |
| Conventional summary (sessions) | HR baseline (last 120 s), exercise, peak (5 s); HR drop 60 s after exercise from the highest 5 s mean between −5 and +15 s; RMSSD of 1 Hz RR; SmO2 per sensor; THb | phase_conventional (R/es_phase.R) |
| Fixed windows (sessions) | 300 s: end of baseline, end of resistance part, end of each block ≥ 300 s, start of recovery; linear detrending | phase_windows, win_read (R/es_phase.R) |
| Similar continuation | SampEn (m = 2) at a tolerance in units; A/B = exp(−SampEn) with counts; NA when A < 10; one tolerance per comparison; sessions also at 0.2 SD of the window | sampen_report (R/es_core.R) |
| DFA α1 | boxes of 4–16 s (1 Hz) or 4–16 beats (RR), linear detrending | dfa (R/es_core.R) |
| Higuchi FD (computed, not shown in 1.0.0) | k = 1–8; FD = −slope of log L(k) on log k | higuchi_fd (R/es_core.R) |
| Coupling (tests) | ρDCCA of HR and SmO2, recorded and residual, 8–128 s | dcca_rho (R/es_complexity.R) |
| Internal load (tests and sessions) | TRIMP (Banister) = Σ x·a·e^(bx)·dt/60, a = 0.64, b = 1.92 for men (default), a = 0.86, b = 1.67 for women with x = (HR − HR at end of baseline)/(HRmax − HR at end of baseline), clipped to 0–1, from the end of baseline; HRmax entered or highest 5 s mean of the session (tests: peak of the test, resting HR before the first watt) | trimp_banister (R/es_load.R) |
| Organisation of the load | load pulses = rise of the 5 s mean HR ≥ 15 bpm followed by a fall ≥ 10 bpm, ≥ 20 s apart; pulses per 10 min; burstiness B = (σ − μ)/(σ + μ) of inter-pulse intervals (NA with < 4 intervals); spread = normalised entropy of pulse counts in 5 equal parts; evenness = normalised entropy of TRIMP in 1 min bins | load_pulses, burstiness, load_organisation (R/es_load.R) |
| Repeated sets (sessions) | cardiac cost = mean HR above baseline from set start to 60 s after; return level = HR above baseline in the last 10 s of the following rest; SmO2 desaturation | phase_repetitions (R/es_phase.R) |
| Cost index, perturbation point | (cost − first repetition of the same exercise) / mean first-repetition cost; point = first repetition with index and median of later indices ≥ 0.20; RR lag-1 autocorrelation, SD and SampEn 300 s before and after | cost_point, cost_context |
| Repeatability of the recorded response | cross-SampEn (m = 2) of each repeated response against the first repetition; tolerance 0.2 × median SD of first responses | xsampen_report |
| Moving windows (tests) | residual SD and α1, 120 s, 30 s steps | rolling_complexity |
| Comments | DFA ≥ 1.25 slow wandering, 0.9–1.25 persistent, 0.6–0.9 weakly correlated, < 0.6 uncorrelated; continuation ±5 points = similar; FD ≥ 1.8 noise-like, 1.4–1.8 random walk, < 1.4 smooth (descriptive) | comment_dfa, comment_cont, comment_fd |

| Automatic periods (sessions without phases) | load pulses as above; baseline ends at the onset (last second within 3 bpm of the running minimum) of the first pulse peaking ≥ 30 bpm above the 5th percentile of the 5 s mean HR; each bout from pulse onset to the last second within 3 bpm of its peak; recovery after the last bout | auto_phases (R/es_load.R) |
| Tasks | 1 s grid; HR start = mean of first 5 s, peak = highest 5 s mean, t50 = first second at half the rise, end change = slope over the last 30 s × 30; SmO2 desaturation = start − lowest 5 s mean (values outside 0–100 removed); spread of local load = normalised Shannon entropy of the desaturations; asymmetry = (right − left)/mean, when the mean ≥ 10 pp; Kendall's W on people with every variation; bouts > 1.5 × family median cut to the median | task_read, task_grid, task_readings, task_concordance, task_trim (R/es_task.R) |
