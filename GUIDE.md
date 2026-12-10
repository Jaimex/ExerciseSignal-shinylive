## Start with a question

Open Learn for three guided recordings, or Tutorial for the interactive demonstration and this guide. ExerciseSignal 1.0 is a work in progress; updated versions are released with a change log. First predict what the recovery trace or ramp will show. Reveal the explanation, then open the analytical page. Use the switch to explore patterns after inspecting the conventional summary. For a team discussion in Portuguese, open COMEÇAR_AQUI.html from this laboratory archive.

## ExerciseSignal user guide

ExerciseSignal reads three kinds of record. **Tests** are incremental tests recorded with power: the response is read against the load, then what the load does not explain. **Tasks** are short bouts of the variations of an exercise family (for example six kinds of squat): they show how each variation shares the load between heart and muscles and how people differ. **Sessions** are exercise sessions: they are read by phase, set by set and in comparable windows. In all three, the conventional summary comes first and a switch adds the systems layer.

### Part A. Quick start

1. In **Data**, choose what to read (Tests, Tasks or Sessions) and the source: the project database or a CSV file of your own.
2. Look at the continuous record in the preview, then press **Open** (database) or **Analyse and open** (CSV).
3. Read the conventional summary. Rows appear only for signals that were recorded.
4. Switch on **Explore the pattern behind the summary** (one switch on each of the Tests, Tasks and Sessions pages). Readings appear only where they can be computed, each with a short comment.
5. Use **Compare tests** or **Compare sessions** for two or more records at one tolerance.

### Part B. Step by step

#### Step 1. Prepare the file

| Kind | Required | Optional |
|---|---|---|
| Test | time_s, power_w (W) | hr_bpm, smo2_pct, srpe, rr_ms (one row per beat) |
| Task (one bout) | file named Family_Person_Variation.csv with TIME (hh:mm:ss ms) and HeartRate(bpm) | up to four SmO2 columns named Left … and Right …; a Stab_Mean row |
| Session | time_s and at least one of hr_bpm, rr_ms, smo2_* | phase (baseline, exercise names, rest, recovery), segment_id, thb_* |

Any sampling rate is placed on a 1 s grid; gaps over 3 s stay empty. In sessions, phase names containing "baseline" are read as baseline, names starting with "rest" or "end_" as rests, the last block named "end", "recovery" or "post" as recovery, and every other name as exercise. Without a phase column, baseline, bouts of exercise, rests and recovery are found from heart rate: the baseline ends at the onset of the first rise that peaks at least 30 bpm above the resting level, and each bout runs from the onset of a load pulse to the last second within 3 bpm of its peak. Check the periods in the plot before reading the windows. RR samples more than 20% from the running median of 11 samples are interpolated, and the share is shown.

#### Step 2. Read a test

The summary has one row per domain: work, heart, muscle oxygen (if recorded) and dynamics. With the complexity layer, three boxes answer: what magnitude was reached; did the response follow the load (gain per watt, delay, drift); and what the load does not explain (residual SD, similar continuation, DFA α1). Choose the sex of the person for the TRIMP weighting; the accordion at the bottom gives the TRIMP of the test, whose peak HR can anchor the person's sessions. Below them: the timeline with the response predicted from power (dashed), recovery after cessation, the readings along the test, the whole-stretch table and HR–SmO2 coupling before and after removing the load.

#### Step 3. Read a task

Choose a family, a variation and a person. **One bout** gives the conventional readings: HR at the start and at the peak, its rise and the time to half the rise, and the desaturation of each muscle site. With the switch on, three readings of how the response was organised are added: the spread of peak desaturation over the sites (1 = every site reached the same peak desaturation, whenever it occurred; lower = one or two sites desaturated much more), the left–right asymmetry of each muscle pair (shown when the pair desaturates by at least 10 points on average) and the change of HR and SmO2 in the last 30 s (bouts of at least 30 s). **Compare variations** draws one line per person across the variations of the family, with the median. With the switch on, two cards follow. The first asks whether the hardest variation is the same for everyone. It shows the first choice (the variation with the largest value) and in how many people, and Kendall's W for the order of all variations on the people with every variation (1 = same order for everyone, 0 = no agreement); people can agree on the first choice and disagree on the rest. The second asks whether the difference between the two muscles appears early or builds during the bout: desaturation of each muscle from the first 5 s in an early window (20–29 s) and a late window (the 10 s that end 10 s before the usual end), for people with valid data at all four sites in at least 80% of the seconds that each window should contain (seconds missing from the file count as invalid). Bouts of 60–120 s are too short for sample entropy or DFA. Files that run far beyond the other bouts of their family are cut to the family median.

#### Step 4. Read a session

The summary reports the session structure, HR (baseline, exercise, peak, drop 60 s after exercise), heart-rate variability (RMSSD), SmO2 per sensor and total haemoglobin, as recorded. The systems layer reads fixed 300 s windows (end of baseline, end of the resistance part, end of a long exercise block, start of recovery). For each window: detrended SD; similar continuation at the session's tolerance and at 0.2 SD of the window (the second removes the size of the fluctuations); DFA α1. Windows are anchored to the periods of the record, not to clock times. Read changes between windows of the same person, not absolute values.

#### Step 4a. Internal load and how it was delivered

The card "Internal load of the session and how it was distributed in time" gives Banister's training impulse (TRIMP) from the end of baseline: each second is weighted by the fraction of HR reserve used (resting HR from the end of baseline). Enter maximal HR if it is known (the peak of an exhaustive test is a good value); otherwise the highest 5 s mean of the session is used and TRIMP is relative to the session's own range. Choose men or women for the weighting; men is the default. Load pulses are rises of the 5 s mean HR of at least 15 bpm followed by a fall of at least 10 bpm, at least 20 s apart. Read four numbers: pulses per 10 min (how intermittent), burstiness of the intervals between pulses (−1 regular alternation, about 0 random timing, towards +1 pulses clustered in bursts; not shown with fewer than four intervals), spread of pulses over five equal parts of the session (1 = whole session) and evenness of TRIMP over 1 min bins (1 = steady accumulation). Two sessions with the same TRIMP can differ in all four.

#### Step 4b. Each set as a perturbation

For sessions with a repeated exercise, the card "Load, response and recovery of each set" treats every set as a perturbation. Cardiac cost: mean HR above baseline from the start of the set to 60 s after it. Return level: HR above baseline at the end of the following rest. Cost index: the extra cost of a repetition over the first repetition of the same exercise, as a share of a typical first-round set. The magenta line marks, retrospectively, the first repetition that reaches +0.20 and from which the median of the remaining repetitions stays at or above +0.20; single later sets may fall below it. Up to here everything is read from HR, a conventional internal-load measure. With the pattern layer on, the table adds the cross-sample entropy of each repeated set against the first repetition (repeatability of the recorded response: low values mean that more short patterns of the first response continue in the later one), and the summary row reports RR sample entropy in the 300 s before and after the point. The RR readings describe the local dynamics; they come from the same cardiac activity and do not independently confirm fatigue. The index assumes the same exercise was done with the same external load, which the files do not record.

#### Step 5. Compare

Two tests are shown side by side; three or more as a table. Each test is a different person, so differences are between people. Sessions are compared window by window at one tolerance for all sessions shown.

#### Step 6. Export

The Tests page exports an XLSX with the conventional summary, the response to power, recovery, the whole-stretch readings, coupling and every sample.

### Part C. What this approach can and cannot say

| Reading | What it says | What it does not say |
|---|---|---|
| TRIMP and its organisation (pulses per 10 min, burstiness, spread, evenness) | How much internal load the session imposed and how it was delivered in time | The external load; with the session peak as maximal HR, TRIMP is relative to that session |
| Cost index and perturbation point (HR only) | Whether a nominally repeated exercise cost more HR above baseline than its first repetition, and, retrospectively, from which set the median of the remaining sets stayed raised | Why: load, rest, posture or fatigue; the external load per set is assumed equal |
| Cross-sample entropy of repeated sets | How often short patterns of the response to the first repetition continue in the response to a later repetition | Whether the overall shape, the peak timing or the external load were the same |
| Sample entropy (SampEn, m = 2), shown with similar continuation = exp(−SampEn) | Of the pairs of 2 s patterns that matched within the tolerance, the share still matching at the third second | Whether the person is adapted or fatigued; at a common tolerance it also follows the size of the fluctuations |
| DFA α1 (4–16 s or 4–16 beats) | How fluctuations are correlated over that range: about 0.5 uncorrelated, 1.0 persistent, above 1.25 slow wandering | 1 Hz HR α1 is not the beat-to-beat α1 of threshold studies; with RR sampled at 1 Hz, 0.75 is approximate |
| Task readings (HR rise, desaturation per site, spread of peak desaturation, asymmetry, early and late difference between muscles, Kendall's W) | Where a variation puts the load, on which side, when the difference between muscles appears, and whether people agree on the hardest variation | Why; the external load and the number of repetitions are not in the files |
| HR–SmO2 coupling (tests) | Whether the two signals move together before and after removing the load | Why they are associated |

The comments are descriptive conventions, not validated thresholds. None of these readings has been validated against outcomes or decisions.
