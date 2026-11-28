# simttepower 0.3.0

Two more analysis functions, still with no dependency beyond
`survival`, and a fix for a way the rejection rules could report zero
power for a whole analysis without saying anything.

* `analysis_aft()`: a parametric accelerated-failure-time fit
  (`survival::survreg()`, Weibull by default). The estimand is an
  acceleration factor rather than a hazard ratio, reported per term on
  survreg's log-time scale, so `0` is no effect and **positive means
  longer event times**. That is the opposite direction to
  `analysis_coxph()`'s log hazard ratio, and because both name their
  terms the same way, one `truth` will match both and be right for only
  one of them. The help page has a table of which direction is a
  benefit for each built-in; read it before declaring a `truth`.
* `analysis_milestone()`: the difference in Kaplan-Meier survival at a
  prespecified landmark time `t`, with the standard error from the two
  arms' Greenwood standard errors. `t` is required, and a `t` beyond
  either arm's follow-up is refused rather than extrapolated, the same
  discipline `analysis_rmst()` applies to `tau`.

## A silent zero becomes an error

`summary()` caught every error the rejection rule raised and recorded
it as a non-rejection. The errors it was hiding are configuration
problems that affect whole analyses, so the effect was a `reject_rate`
of 0 presented as a result. Two cases, both now loud:

* An analysis reporting one p-value per term, such as
  `analysis_coxph(formula = ~ arm + age)`, left the rule unable to
  choose between `p_armexperimental` and `p_age`. It now says so, and
  `summary(res, p_col = "p_armexperimental")` is the answer.
* A `truth` naming one estimand's estimate column, in a run that also
  registers an analysis naming its own differently, now reports the
  mismatch instead of recording that analysis as never rejecting. A row
  that reported no estimate at all, such as a failed fit or a log-rank
  test, is unchanged and still counts as no rejection.

Runs that were already unambiguous are unaffected. A run that now
errors was previously reporting a wrong number.

# simttepower 0.2.0

Two analysis functions for the case a PK/PD-driven hazard tends to
produce: an effect that is not proportional over time, because the drug
accumulates, or acts with a delay, or wanes.

* `analysis_rmst()`: the difference in restricted mean survival time
  between two arms, up to a horizon `tau`. An effect measure that stays
  interpretable when the hazard ratio does not. Returns `estimate`,
  `se`, `p`, `tau` and `converged`, so both rejection rules read it and
  `summary()` carries a standard error for it. `tau = NULL` uses the
  largest horizon both arms support and refuses, rather than
  extrapolates, a longer one.
* `analysis_wlr()`: the Fleming-Harrington weighted log-rank test.
  `rho` shifts weight between early and late events; `rho < 0` is the
  one to reach for when separation emerges late. `analysis_logrank()` is
  now the `rho = 0` case of this function and is unchanged in
  behaviour.

Both need only `survival`, already a `Suggests`.

* `plot_power()`'s `se_col` no longer guesses a `"<y>_se"` column. It
  uses `reject_se` for the default `y`, and otherwise draws a ribbon
  only from a column you name. The guess could never match anything
  `summary()` produced.
* The analysis-function contract is documented as what the engine
  actually does, `function(events) -> named numeric`, with the closure
  pattern for passing options.

# simttepower 0.1.0

First release. A companion to [simtte](https://github.com/csetraynor/simtte)
(>= 1.1.0): trial replication and simulation-based power/operating-
characteristic analysis on top of simtte's single-cohort PK/PD
time-to-event simulator.

## Design and grid objects

* `arm()`, `trial_design()`: define one or more trial arms (any
  `sim_tte_ode()` argument set, plus a label) and collect them with
  their analysis function(s).
* `scenario_grid()`: cross a base design against one or more varied
  factors -- a model parameter, a formula coefficient, a dosing
  regimen, a sampling schedule, sample size, follow-up, or covariate
  distribution -- via `expand.grid()`-style crossing, with an optional
  per-scenario `truth` for direction-aware rejection.

## Analysis functions and rejection rules

* `analysis_coxph()`, `analysis_logrank()`: built-in analysis
  functions covering the estimand boundary (simulation-side parameters
  are truth; an analysis function estimates a contrast/coefficient from
  simulated events and their `arm`/`regimen`/`dose`/`covariates`
  labels). Any `function(events, ...) -> named numeric` also works.
* `reject_default()` (`p < alpha`, auto-detecting the p-value column),
  `reject_direction()` (additionally requires the estimate's sign to
  match a scenario's declared `truth`).

## Execution

* `power_sim()`: the replication engine. Sequential by default;
  `workers = ` dispatches across local worker processes (PSOCK,
  cross-platform, or fork, Unix-only) with byte-identical results to
  the sequential run for the same seed. `clear_cache = ` optionally
  clears simtte's compiled-model cache after a run.
* `power_sim_chunks()`/`power_sim_chunk()`/`power_sim_merge()`: split a
  run into independent chunks that can execute as separate processes --
  on a job scheduler (SGE/Slurm array-job templates ship in
  `inst/templates/`) or just in a loop on one machine -- and merge them
  into the same result a single `power_sim()` call would have produced.
  No scheduler dependency: plain files are the entire mechanism.

## Summarising and plotting

* `summary.simttepower_result()`: one row per scenario x analysis
  operating-characteristic summary (rejection rate and its binomial SE,
  error counts, median event/runtime summaries).
* `plot_power()`: a power/operating-characteristic curve over one
  varied factor from that summary, with an optional second factor
  (colour), a facet, and a binomial CI ribbon. Needs `ggplot2`
  (`Suggests`).
