## How to use this demonstration

ExerciseSignal 1.0.0 runs on the project database only: 18 incremental cycling tests, 461 bouts of 36 exercise variations (six families, 34 people) and three exercise sessions, all de-identified. Choose a page (Tests, Tasks, Sessions), choose a record, read the conventional summary, then switch on **Systems view: how the response is organised** at the top of the page. Each page opens with a short explanation, and each plot has a note on how to read it. The worked cases above open the right page with the right selection.

The interpretations are descriptive. They have not been validated against outcomes, and none of them says whether a response is good or bad.

### Part A. Conventional summary and systems view

The **conventional summary** answers *how much*: means, peaks, rises, desaturation, recovery and training impulse (TRIMP). It is what most reports already contain, and it is read first because the systems view only makes sense against it.

The **systems view** answers *how*. It treats the person as a set of parts (heart, muscles, the two sides of the body) that respond together to a load, and it asks how that response was organised. Six properties recur across the three pages.

| Property | Question | Where |
|---|---|---|
| Distributed | Was the response shared across muscle sites and sides, or concentrated? | Tasks |
| Timed | Did heart and muscles respond together, or one after another? | Tasks |
| Coordinated | Did one dominant pattern describe how the parts varied, or did they vary independently? | Tests, Tasks |
| Changing | Was there a steady state? What does the load leave unexplained? | Tests, Tasks, Sessions |
| Organised | Was the effort delivered regularly, at random or in clusters; spread over the session or concentrated? | Sessions |
| Individual | Is the hardest option the same for everyone? | Tasks |

Which readings can be used depends on the length of the record. Sample entropy and DFA need hundreds of samples of a reasonably steady signal, so they are used in tests (the stretch of the ramp) and in five-minute windows of sessions. A task bout lasts 60–120 s, too short for them, so the systems view of tasks relies on how the parts of the response relate to each other instead.

### Part B. The indicators, page by page

#### Tests (incremental cycling)

| Indicator | What it measures | How to read it |
|---|---|---|
| Peak power, HR, SmO2 | What was reached | Conventional summary |
| Response predicted from power | HR and SmO2 modelled from the power profile (a first-order model with one time constant when power rises and another when it falls) | Dashed in the timeline; the residual is observed minus predicted |
| Residual SD | Size of what power does not explain | Larger = more of the response not accounted for by the load |
| Sample entropy (m = 2) at a stated tolerance in bpm | How often short patterns of the residual repeat | Lower = more regular. Always read with its tolerance: the same fluctuations look less predictable at a smaller tolerance |
| Similar continuation = exp(−SampEn) | Share of matching pairs of two points that still match at three | Easier to read than SampEn; same information |
| DFA α1 (4–16 s; RR intervals over 4–16 beats) | Persistence of fluctuations | About 0.5 uncorrelated, 1.0 persistent, above 1.25 slow wandering. 0.75 is a beat-to-beat threshold reference and is not applied to 1 Hz data |
| HR–SmO2 coupling (DCCA) before and after accounting for power | Whether heart and muscle still vary together | Grey: recorded signals, which share the response to power. Magenta: residuals |
| TRIMP of the test | Internal load of the ramp | HR reserve from the seated rest to the test peak; weighting by sex, identified from the warm-up power fixed by the protocol (75 W men, 50 W women) |

#### Tasks (short exercise bouts)

| Indicator | What it measures | How to read it |
|---|---|---|
| HR start, peak, rise, time to half the rise | Cardiovascular response | Conventional summary |
| TRIMP of the bout | Internal load | HR reserve of each person taken from that person's own bouts (lowest start to highest peak); compares variations within a person, not with tests or sessions |
| Desaturation of each site | Local response of each muscle site | Start minus lowest 5 s mean, in percentage points |
| Distribution: spread of peak desaturation (0–1) | How the peak desaturations are shared over the four sites | 1 = every site reached the same peak; lower = concentrated on one or two sites |
| Distribution: asymmetry of a muscle pair | (right − left) / mean of the pair | Within ±0.20 similar; positive larger on the right, negative on the left. Computed when the pair desaturated by at least 10 percentage points |
| Timing: spread of half-response times (s) | Range of the times at which HR and each site reached half of their own response | Under 10 s, heart and muscles responded almost together; over 30 s, widely staggered. Diamonds in the bout plot |
| Coordination: participation ratio of the sites (1–4) | Participation ratio of the correlations between the time courses of the sites that desaturated at least 5 percentage points | Near 1 = one dominant temporal pattern accounts for most of the variation across sites (sites can contribute to it in opposite directions); higher = more patterns are needed, up to the number of sites when each varies independently |
| Stability: HR change in the last 30 s | Whether HR had settled | Over +3 bpm, still rising: a longer bout of the same variation would cost more |
| First choice and Kendall's W (0–1) | Whether people agree on which variation produces the largest value | People can agree on the first choice and disagree on the rest. W = 1 when everyone ranks all variations alike |
| Early and late difference between muscles | Whether the contrast between two muscles is set early (20–29 s) or keeps changing | Group medians can stay put while most individuals change |
| Sensor check | Changes of 20 percentage points or more in one second | Faster than muscle oxygenation can change; the site is flagged, not removed |

#### Sessions (whole exercise sessions)

| Indicator | What it measures | How to read it |
|---|---|---|
| Duration, HR, RMSSD, SmO2 | What the session was like | Conventional summary |
| TRIMP | Internal load | Session peak used as maximal HR; weighting by the athlete's sex (Case 1 and Case 3 women, Case 2 man). Both are fixed in the demonstration |
| Load pulses per 10 min | How intermittent the session was | A pulse is a rise of at least 15 bpm (5 s mean HR) that falls back by at least 10 bpm |
| Burstiness (−1 to 1) | Regularity of the gaps between pulses: (SD − mean) / (SD + mean) | −1 regular alternation; about 0 random; towards +1 clusters separated by long gaps |
| Spread (0–1) | How the pulses are distributed over five equal parts of the session | 1 = the same number of pulses in every part |
| Evenness (0–1) | How evenly the TRIMP accumulated over the minutes | 1 = the same TRIMP every minute (the cumulative curve on the diagonal) |
| Cardiac cost of each set and cost index | Mean HR above baseline from the start of a set to 60 s after it, relative to the first repetition of the same exercise | The magenta line marks, retrospectively, the set from which later repetitions kept costing at least 20% more |
| Five-minute windows (SD, SampEn at one tolerance, DFA α1) | How the fluctuations changed between comparable phases | Read the SD first; compare like phases (baseline, end of the resistance part, end of the run, recovery) |

### Part C. What this approach can and cannot say

- **It describes.** Every reading summarises the record shown. None is a diagnosis, a prediction or a target, and none has been validated against outcomes.
- **Comparisons are between people.** Each test and each session comes from a different person, and every task variation was performed once by each person. Differences are between people or between conditions, not changes over time within a person.
- **Thresholds are reading aids.** The cut-offs used in the comments (for example burstiness −0.3, spread 0.9, W 0.7) are descriptive conventions chosen for teaching, not normative values.
- **Assumptions matter.** TRIMP depends on the resting and maximal HR assumed; entropy depends on its tolerance; the time course of the difference between muscles depends on where the early window is placed. The pages state these choices where they are made.
- **Short records limit the methods.** Bouts of 60–120 s are read through the relations between their parts, not through entropy or fractal measures.
- **Sensor quality comes first.** A reading of a site whose signal jumps faster than physiology allows should not be interpreted.
