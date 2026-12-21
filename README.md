# The Substrate, the Process and the State: simulation and analysis code

This repository reproduces every figure, table and number of the illustrative
example in the manuscript *The Substrate, the Process and The State: A Dynamic
Framework for Emotional Convergence in Empathy*.

The example is a **simulation**. Four two-person interactions are generated in
which the answer is known by construction, and the analysis is applied to them
to show what each measure does and does not recover. The repository contains
no empirical data.

---

## Requirements

- **R** (tested with R 4.3.3). The analysis uses base R and `stats` only.
- Optional, for single scripts:
  - `10_animation.R`: the R package [`gifski`](https://cran.r-project.org/package=gifski)
    or `magick`, or an ImageMagick binary on the `PATH`.
  - `99_verify_crqa.R`: the R package [`crqa`](https://cran.r-project.org/package=crqa).
  - `tools/build_supplement_docx.js`: Node.js and the npm package
    [`docx`](https://www.npmjs.com/package/docx) (installed by `npm install`).

---

## Quick start

Run everything from the repository folder:

```bash
Rscript run_all.R           # radius, main-text numbers, all figures and tables (about 40 s)
Rscript 09_sensitivity.R    # Table S11, 300 draws (about 2 min)
```

Optional:

```bash
Rscript 10_animation.R      # animated trajectories (GIF)
Rscript 99_verify_crqa.R    # check against the crqa package
cd tools && npm install && node build_supplement_docx.js   # Word file of the Supplementary Material
```

Figures are written as 300 dpi PNG files; `FIG_FORMAT=pdf Rscript run_all.R`
writes vector PDFs instead. Every script can also be run on its own once
`output/radius_pseudo.txt` exists.

All results go into two folders:

| folder | contents |
|---|---|
| `fig/` | Figure 1 (`fig_trajectories`), Figure 2 (`fig_approaches`), Figures S1 to S3 (`fig_S_timecourses`, `fig_S_schema`, `fig_S_profile`), and the animation `fig_trajectories_animated.gif` |
| `output/` | `analysis_output.txt` (printed output of `run_all.R`, including every number in the main text), `sensitivity_output.txt`, `radius_pseudo.txt` (the recurrence radius), `Supplementary_Material.docx`, and `supp_csv/` with one CSV file per supplementary table |

---

## Files

| file | purpose |
|---|---|
| `01_simulate.R` | generates the data: `simulate_trials(seed)` returns one draw of the four trials; `cases` is the reported draw (seed 11) |
| `02_core.R` | analysis settings and all shared functions: embedding, distance matrices, the pseudo-dyad radius, episodes of congruence, and the decomposition of the distance change. Sourced by every later script; prints and plots nothing |
| `03_radius.R` | sets the recurrence radius on pseudo-dyads and writes `output/radius_pseudo.txt` |
| `04_analysis.R` | prints every number reported in the main text |
| `05_figure_trajectories.R` | Figure 1 |
| `06_figure_approaches.R` | Figure 2 |
| `07_supplement_tables.R` | Tables S1 and S3 to S10, as CSV files |
| `08_supplement_figures.R` | Figures S1 to S3 |
| `09_sensitivity.R` | Table S11: 300 draws, each with a pseudo-dyad |
| `10_animation.R` | optional: the trajectories unfolding over time, as a GIF |
| `99_verify_crqa.R` | optional: compares the recurrence matrix and the episodes with the `crqa` package |
| `run_all.R` | runs `03` to `08` in order |
| `tools/build_supplement_docx.js` | builds `output/Supplementary_Material.docx` from `output/supp_csv/` and `fig/` |

---

## The four trials

| | trial | what is built in |
|---|---|---|
| A | Coupling without convergence | the observer follows the target's movement 30 time points behind, from a distant start, and stops short of the target's state |
| B | Coupling and convergence | the observer starts where the target starts and follows its whole movement 30 time points behind |
| C | Shared affect | both follow the same course at the same time, without delay |
| D | Emotion co-sharing | one joint course, with the lead changing hands three times |

Each person's state is a point in a two-dimensional valence–arousal space,
followed over 400 time points. In trials A to C the target is the same
series, so any difference between these trials lies in the observer's
relation to the target. Trial D has no fixed target: the labels "target" and
"observer" mark positions in the comparison, not roles.

---

## What the analysis computes

**State vectors.** Valence and arousal of each person are combined into one
state vector per time point by time-delay embedding (dimension D = 3, delay
τ = 10), so that a state describes a short stretch of movement. All distances
are Euclidean distances between these state vectors.

**Coupling** (the substrate). The lagged cross-correlation of the two series,
raw and detrended, over delays of ±60 time points.

**Congruence** (the state). In the distance matrix of a dyad, a recurrence
point is a pair of time points at which the two states are closer than the
radius ε. An episode of congruence is a diagonal line of at least 20
consecutive recurrence points within ±90 time points of delay: a
correspondence that is reached and then held. Episodes are classified by
their delay as target-led, simultaneous (within ±15) or observer-led.

**Approach** (the process). Every change in distance from one time point to
the next is split exactly into the part produced by the observer's step and
the part produced by the target's step (each the mean over the two orders in
which the steps can be taken). Summed over the steps at which the two are
farther apart than ε, each part is the distance that person has closed
(positive) or opened (negative). At the same moment this is the bottom row
of Figure 1. Summed along every other delay it gives the approach profile
(Figure S3, Table S9). In the distance matrix, the observer's part is the
change along a row and the target's part the change along a column; the
arrows of Figure 2 show this direction.

**The radius ε** is set on pseudo-dyads: the observer of one simulated draw is
paired with the target of the next draw of the same constellation (the last
observer with the first target). The two share the scripted course but do not
respond to each other. ε is the distance below which 5% of all their pairs of
time points fall, over the whole distance matrix, pooled over 300 draws and
the four constellations (ε = 1.157). The same ε is used for all four trials.

---

## Reproducibility

1. **Seed and order of generation.** The reported trials are
   `simulate_trials(11)`. Within a draw the observers are generated in the
   order A, C, B. One random stream feeds all of them, so changing this order
   gives each observer different random numbers and changes every reported
   decimal.
2. **The radius** is read from `output/radius_pseudo.txt`, which `03_radius.R`
   writes from draws 1 to 300. Changing the number of draws, the simulation,
   the set of constellations or the target rate changes ε and every result
   that depends on recurrence. Without this file, `02_core.R` stops before the
   recurrence-based objects and says so.

With these settings unchanged, `run_all.R` and `09_sensitivity.R` reproduce
the reported values exactly (tested with R 4.3.3).

---

## Verification against `crqa`

`99_verify_crqa.R` computes the recurrence matrix of each trial with
`crqa::crqa(..., method = "mdcrqa")` and compares it with the one computed
here, element by element; it then recomputes the episodes from the package's
matrix. The script sets `rescale = 0` and `normalize = 0` so that ε denotes the
same distance in both implementations.

---

## Mapping to the manuscript

Tables are in `output/supp_csv/`, figures in `fig/`.

| manuscript | produced by |
|---|---|
| numbers in the main text | `04_analysis.R` (in `output/analysis_output.txt`) |
| Figure 1 | `05_figure_trajectories.R` (`fig_trajectories`) |
| Figure 2 | `06_figure_approaches.R` (`fig_approaches`) |
| Figures S1 to S3 | `08_supplement_figures.R` |
| Tables S1 and S10 | `S1_S10_parameters.csv` |
| Table S2 | prose description of `01_simulate.R` |
| Tables S3, S4, S5 | `S3_ami.csv`, `S4_fnn.csv`, `S5_embedding.csv` |
| Table S6 | `S6_radius.csv` (radius per rate in `S6_radius_pseudo.csv`) |
| Table S7 | `S7_episodes.csv` |
| Table S8 | `S8_approaches.csv`, `S8_approaches_D.csv` |
| Table S9 | `S9_profile.csv` |
| Table S11 | `S11_patterns.csv`, `S11_sensitivity.csv` (from `09_sensitivity.R`) |

---

## License and citation

The code is released under the MIT License (see `LICENSE`). Citation details
will be added when the article is published.
