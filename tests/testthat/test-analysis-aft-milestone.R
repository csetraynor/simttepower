# analysis_aft() and analysis_milestone(), added in 0.3.0.
#
# Both delegate their fitting to survival, so what is tested here is
# simttepower's own part: which columns are read, how the two arms are
# combined, the sign conventions, the horizon discipline, and that a
# degenerate fit reports converged = 0 instead of erroring upward.

# Two arms with a clear survival difference, built without the simulator
# so these tests stay fast and deterministic. The experimental arm has
# the higher hazard, so it has the shorter event times.
.am_events <- function(seed = 6, n = 60, end = 24,
    rate_comparator = 0.05, rate_experimental = 0.14) {
    set.seed(seed)
    ev <- rbind(
        data.frame(sim_time = pmin(stats::rexp(n, rate_comparator), end),
            sim_status = 1L, arm = "comparator"),
        data.frame(sim_time = pmin(stats::rexp(n, rate_experimental), end),
            sim_status = 1L, arm = "experimental"))
    ev$arm <- factor(ev$arm, levels = c("comparator", "experimental"))
    ev
}

# S(t) and its Greenwood standard error on the probability scale, from a
# one-sample KM fit, computed independently of what analysis_milestone()
# reads out of survival's summary.
.greenwood_milestone <- function(time, status, t) {
    f <- survival::survfit(survival::Surv(time, status) ~ 1)
    at <- which(f$time <= t)
    if (!length(at)) return(c(surv = 1, se = 0))
    i <- max(at)
    s_t <- f$surv[i]
    d <- f$n.event[at]
    n <- f$n.risk[at]
    keep <- d > 0 & n > d
    # Greenwood: var(S(t)) = S(t)^2 * sum d_i / (n_i (n_i - d_i))
    c(surv = s_t,
        se = s_t * sqrt(sum(d[keep] / (n[keep] * (n[keep] - d[keep])))))
}

# ---------------------------------------------------------------------
# analysis_aft()
# ---------------------------------------------------------------------

test_that("analysis_aft() matches a direct survreg() fit", {
    skip_if_not_installed("survival")
    ev <- .am_events()
    got <- analysis_aft(ev)

    fit <- survival::survreg(
        survival::Surv(sim_time, sim_status) ~ arm, data = ev,
        dist = "weibull")
    tab <- summary(fit)$table

    expect_equal(got[["estimate_armexperimental"]],
        tab["armexperimental", "Value"])
    expect_equal(got[["se_armexperimental"]],
        tab["armexperimental", "Std. Error"])
    expect_equal(got[["p_armexperimental"]], tab["armexperimental", "p"])
    expect_identical(got[["converged"]], 1)
})

test_that("analysis_aft() reports no intercept or scale term", {
    skip_if_not_installed("survival")
    got <- analysis_aft(.am_events())
    expect_false(any(grepl("Intercept", names(got))))
    expect_false(any(grepl("scale", names(got), ignore.case = TRUE)))
    expect_setequal(names(got),
        c("estimate_armexperimental", "se_armexperimental",
            "p_armexperimental", "converged"))
})

test_that("analysis_aft()'s sign is positive when an arm outlives the other", {
    skip_if_not_installed("survival")
    # Reverse the levels so the longer-lived arm is the non-reference one:
    # its event times are longer, so the log-time coefficient is positive.
    ev <- .am_events()
    ev$arm <- factor(ev$arm, levels = c("experimental", "comparator"))
    got <- analysis_aft(ev)
    expect_gt(got[["estimate_armcomparator"]], 0)
})

test_that("analysis_aft() and analysis_coxph() sign the same effect oppositely", {
    skip_if_not_installed("survival")
    # This is the trap the documentation warns about: both name the term
    # the same way, so one `truth` matches both, but a benefit is a
    # negative Cox log-HR and a positive AFT log-time coefficient.
    ev <- .am_events()
    cox <- analysis_coxph(ev)[["estimate_armexperimental"]]
    aft <- analysis_aft(ev)[["estimate_armexperimental"]]
    expect_gt(cox, 0)   # higher hazard
    expect_lt(aft, 0)   # shorter times
    expect_lt(cox * aft, 0)
})

test_that("analysis_aft() reports a degenerate fit rather than erroring", {
    skip_if_not_installed("survival")
    ev <- rbind(
        data.frame(sim_time = 5, sim_status = 1L, arm = "a"),
        data.frame(sim_time = 5, sim_status = 1L, arm = "b"))
    ev$arm <- factor(ev$arm, levels = c("a", "b"))
    got <- suppressWarnings(analysis_aft(ev))
    expect_identical(got[["converged"]], 0)
})

test_that("analysis_aft() is reproducible and honours dist", {
    skip_if_not_installed("survival")
    expect_identical(analysis_aft(.am_events()), analysis_aft(.am_events()))
    # a different distribution is a different fit
    expect_false(isTRUE(all.equal(
        analysis_aft(.am_events(), dist = "weibull"),
        analysis_aft(.am_events(), dist = "lognormal"))))
})

# ---------------------------------------------------------------------
# analysis_milestone()
# ---------------------------------------------------------------------

test_that("analysis_milestone() matches an independent KM computation", {
    skip_if_not_installed("survival")
    ev <- .am_events()
    t <- 10
    got <- analysis_milestone(ev, t = t)

    by_arm <- split(ev, ev$arm)
    ref <- .greenwood_milestone(by_arm$comparator$sim_time,
        by_arm$comparator$sim_status, t)
    exp_arm <- .greenwood_milestone(by_arm$experimental$sim_time,
        by_arm$experimental$sim_status, t)

    expect_equal(got[["estimate"]], exp_arm[["surv"]] - ref[["surv"]])
    expect_equal(got[["se"]], sqrt(ref[["se"]]^2 + exp_arm[["se"]]^2))
    expect_equal(got[["p"]],
        2 * stats::pnorm(-abs(got[["estimate"]] / got[["se"]])))
    expect_identical(got[["t"]], t)
    expect_identical(got[["converged"]], 1)
})

test_that("analysis_milestone()'s sign follows the reference arm", {
    skip_if_not_installed("survival")
    got <- analysis_milestone(.am_events(), t = 10)
    # the higher-hazard experimental arm has fewer survivors at t
    expect_lt(got[["estimate"]], 0)
    expect_gt(got[["se"]], 0)

    ev <- .am_events()
    ev$arm <- factor(ev$arm, levels = c("experimental", "comparator"))
    flipped <- analysis_milestone(ev, t = 10)
    expect_equal(flipped[["estimate"]], -got[["estimate"]])
    expect_equal(flipped[["se"]], got[["se"]])
})

test_that("analysis_milestone() gives exactly zero for identical arms", {
    skip_if_not_installed("survival")
    set.seed(3)
    one <- pmin(stats::rexp(40, 0.08), 20)
    ev <- rbind(
        data.frame(sim_time = one, sim_status = 1L, arm = "a"),
        data.frame(sim_time = one, sim_status = 1L, arm = "b"))
    ev$arm <- factor(ev$arm, levels = c("a", "b"))
    got <- analysis_milestone(ev, t = 10)
    expect_equal(got[["estimate"]], 0)
    expect_gt(got[["se"]], 0)
    expect_equal(got[["p"]], 1)
})

test_that("analysis_milestone() requires t and refuses one beyond the data", {
    skip_if_not_installed("survival")
    ev <- .am_events(end = 24)
    expect_error(analysis_milestone(ev), "`t` must be given")
    expect_error(analysis_milestone(ev, t = NULL), "`t` must be given")
    expect_error(analysis_milestone(ev, t = 999),
        "beyond the last observed time.*24")
    expect_error(analysis_milestone(ev, t = -1), "single positive number")
})

test_that("analysis_milestone() needs exactly two groups", {
    skip_if_not_installed("survival")
    ev <- .am_events()
    expect_error(analysis_milestone(ev[ev$arm == "comparator", ], t = 10),
        "exactly two groups")
    expect_error(analysis_milestone(ev, t = 10, group = "nope"),
        "not a column of `events`")
})

test_that("analysis_milestone() reports a failed read rather than erroring", {
    skip_if_not_installed("survival")
    # Nothing but censoring: S(t) is 1 in both arms with no variance, so
    # there is no difference to test.
    ev <- rbind(
        data.frame(sim_time = seq_len(20), sim_status = 0L, arm = "a"),
        data.frame(sim_time = seq_len(20), sim_status = 0L, arm = "b"))
    ev$arm <- factor(ev$arm, levels = c("a", "b"))
    got <- analysis_milestone(ev, t = 10)
    expect_identical(got[["converged"]], 0)
    expect_identical(got[["t"]], 10)
})

test_that("analysis_milestone() is reproducible", {
    skip_if_not_installed("survival")
    expect_identical(analysis_milestone(.am_events(), t = 10),
        analysis_milestone(.am_events(), t = 10))
})

# ---------------------------------------------------------------------
# All four estimands in one run
# ---------------------------------------------------------------------

test_that("power_sim() runs cox, rmst, aft and milestone on the same replicates", {
    skip_if_not_installed("survival")
    design <- trial_design(
        arms = list(
            .test_arm("comparator", n = 20, end = 12),
            .test_arm("experimental", n = 20, end = 12, IC50 = 6)),
        analyses = list(
            cox = analysis_coxph,
            rmst = analysis_rmst,
            aft = analysis_aft,
            ms = function(ev) analysis_milestone(ev, t = 8)))
    g <- scenario_grid(design, over = list(arm = "experimental",
        field = "param.IC50", values = c(6)))
    res <- power_sim(g, n_sims = 2, seed = 42, progress = FALSE)

    expect_setequal(unique(res$results$analysis),
        c("cox", "rmst", "aft", "ms"))
    expect_true(all(is.na(res$results$error)))

    # reject_default() reads each row's own p: a bare `p` for rmst and
    # milestone, p_<term> for cox and aft, which share the column name.
    s <- summary(res)
    expect_identical(nrow(s), 4L)
    expect_setequal(s$analysis, c("cox", "rmst", "aft", "ms"))
    expect_true(all(s$reject_rate >= 0 & s$reject_rate <= 1))
    expect_true(all(s$n_errors == 0))

    ms_rows <- res$results[res$results$analysis == "ms", ]
    expect_true(all(ms_rows$t == 8))
    expect_true(all(ms_rows$se > 0))
})

test_that("a truth naming one estimand's column is refused for the others", {
    skip_if_not_installed("survival")
    # rmst and milestone report a bare `estimate`, cox and aft report
    # estimate_<term>. One `truth` cannot serve both namings, and the
    # mismatch used to be reported as zero power for a whole analysis.
    design <- trial_design(
        arms = list(
            .test_arm("comparator", n = 20, end = 12),
            .test_arm("experimental", n = 20, end = 12, IC50 = 6)),
        analyses = list(cox = analysis_coxph, rmst = analysis_rmst))
    g <- scenario_grid(design, over = list(arm = "experimental",
        field = "param.IC50", values = c(6)),
        truth = list(c(estimate_armexperimental = -0.3)))
    res <- power_sim(g, n_sims = 2, seed = 42, progress = FALSE,
        reject = reject_direction)

    expect_error(summary(res), "did not report")
    expect_error(summary(res), "own power_sim\\(\\) call")

    # Naming the estimand's own column explicitly is the way through, and
    # the Cox analysis then summarises on its own terms.
    s <- summary(res, estimate_col = "estimate_armexperimental",
        p_col = "p_armexperimental")
    expect_identical(nrow(s), 2L)
    expect_true(all(s$reject_rate >= 0 & s$reject_rate <= 1))
})
