# analysis_rmst() and analysis_wlr(), added in 0.2.0.
#
# analysis_rmst() reads the restricted mean and its standard error from
# survival's own survfit summary rather than integrating the curve by
# hand. What is therefore worth testing here is simttepower's own part:
# that the right columns are read, that the two arms' standard errors are
# combined correctly into the difference's, and that tau is chosen and
# enforced as documented. `.greenwood_rmst()` below recomputes the
# per-arm restricted mean and its variance independently, from first
# principles, so the check does not just restate the implementation.

# RMST to `tau` and its Greenwood-type variance, from a one-sample KM
# fit: var = sum over event times t_i <= tau of
#   (integral of S from t_i to tau)^2 * d_i / (n_i * (n_i - d_i)).
.greenwood_rmst <- function(time, status, tau) {
    f <- survival::survfit(survival::Surv(time, status) ~ 1)
    t <- f$time
    s <- f$surv
    n <- f$n.risk
    d <- f$n.event
    keep <- t <= tau
    # S is 1 until the first reported time, then s[j] on [t[j], t[j+1]).
    rmean <- sum(c(1, s[keep]) * diff(c(0, t[keep], tau)))
    v <- 0
    for (i in which(keep & d > 0)) {
        later <- which(keep & t > t[i])
        tail_int <- sum(c(s[i], s[later]) * diff(c(t[i], t[later], tau)))
        if (n[i] > d[i]) {
            v <- v + tail_int^2 * d[i] / (n[i] * (n[i] - d[i]))
        }
    }
    c(rmean = rmean, se = sqrt(v))
}

# Two arms with a clear survival difference, built without the simulator
# so these tests stay fast and deterministic.
.rmst_events <- function(seed = 7, n = 60, end = 24,
    rate_comparator = 0.05, rate_experimental = 0.12) {
    set.seed(seed)
    ev <- rbind(
        data.frame(sim_time = pmin(stats::rexp(n, rate_comparator), end),
            sim_status = 1L, arm = "comparator"),
        data.frame(sim_time = pmin(stats::rexp(n, rate_experimental), end),
            sim_status = 1L, arm = "experimental"))
    ev$arm <- factor(ev$arm, levels = c("comparator", "experimental"))
    ev
}

test_that("analysis_rmst() matches an independent Greenwood computation", {
    skip_if_not_installed("survival")
    ev <- .rmst_events()
    tau <- 15
    got <- analysis_rmst(ev, tau = tau)

    by_arm <- split(ev, ev$arm)
    ref <- .greenwood_rmst(by_arm$comparator$sim_time,
        by_arm$comparator$sim_status, tau)
    exp_arm <- .greenwood_rmst(by_arm$experimental$sim_time,
        by_arm$experimental$sim_status, tau)

    # estimate is the non-reference arm minus the reference arm
    expect_equal(got[["estimate"]], exp_arm[["rmean"]] - ref[["rmean"]])
    # the difference's SE is the root of the summed per-arm variances
    expect_equal(got[["se"]], sqrt(ref[["se"]]^2 + exp_arm[["se"]]^2))
    # p is the two-sided z-test of estimate / se
    expect_equal(got[["p"]],
        2 * stats::pnorm(-abs(got[["estimate"]] / got[["se"]])))
    expect_identical(got[["tau"]], tau)
    expect_identical(got[["converged"]], 1)
})

test_that("analysis_rmst() gives exactly zero for identical arms", {
    skip_if_not_installed("survival")
    set.seed(3)
    one <- pmin(stats::rexp(40, 0.08), 20)
    ev <- rbind(
        data.frame(sim_time = one, sim_status = 1L, arm = "a"),
        data.frame(sim_time = one, sim_status = 1L, arm = "b"))
    ev$arm <- factor(ev$arm, levels = c("a", "b"))
    got <- analysis_rmst(ev)
    expect_equal(got[["estimate"]], 0)
    expect_gt(got[["se"]], 0)
    expect_equal(got[["p"]], 1)
})

test_that("analysis_rmst()'s sign follows the reference arm, and SE is positive", {
    skip_if_not_installed("survival")
    # The experimental arm has the higher hazard, so it spends less time
    # event-free: its RMST is lower and the difference is negative.
    got <- analysis_rmst(.rmst_events())
    expect_lt(got[["estimate"]], 0)
    expect_gt(got[["se"]], 0)

    # Reversing which arm is the reference level flips the sign only.
    ev <- .rmst_events()
    ev$arm <- factor(ev$arm, levels = c("experimental", "comparator"))
    flipped <- analysis_rmst(ev)
    expect_equal(flipped[["estimate"]], -got[["estimate"]])
    expect_equal(flipped[["se"]], got[["se"]])
})

test_that("analysis_rmst()'s default tau is the largest horizon both arms support", {
    skip_if_not_installed("survival")
    # comparator followed to 30, experimental only to 18
    set.seed(5)
    ev <- rbind(
        data.frame(sim_time = pmin(stats::rexp(40, 0.06), 30),
            sim_status = 1L, arm = "comparator"),
        data.frame(sim_time = pmin(stats::rexp(40, 0.06), 18),
            sim_status = 1L, arm = "experimental"))
    ev$arm <- factor(ev$arm, levels = c("comparator", "experimental"))
    expected_tau <- min(vapply(split(ev$sim_time, ev$arm), max, numeric(1)))

    got <- analysis_rmst(ev)
    expect_identical(got[["tau"]], expected_tau)
    # and it equals what asking for that tau explicitly gives
    expect_equal(got[["estimate"]],
        analysis_rmst(ev, tau = expected_tau)[["estimate"]])
})

test_that("analysis_rmst() refuses a tau beyond one arm's data", {
    skip_if_not_installed("survival")
    ev <- .rmst_events(end = 24)
    # the error says what is wrong and names the horizon that was valid
    expect_error(analysis_rmst(ev, tau = 999),
        "beyond the last observed time.*24")
    expect_error(analysis_rmst(ev, tau = -1), "single positive number")
    expect_error(analysis_rmst(ev, tau = c(5, 10)), "single positive number")
})

test_that("analysis_rmst() needs exactly two groups", {
    skip_if_not_installed("survival")
    ev <- .rmst_events()
    one_arm <- ev[ev$arm == "comparator", ]
    expect_error(analysis_rmst(one_arm), "exactly two groups")

    three <- rbind(ev, transform(ev[ev$arm == "comparator", ], arm = "third"))
    three$arm <- factor(as.character(three$arm))
    expect_error(analysis_rmst(three), "exactly two groups")
    # the message points at the per-contrast workaround
    expect_error(analysis_rmst(three), "one analysis per")

    expect_error(analysis_rmst(ev, group = "nope"),
        "not a column of `events`")
})

test_that("analysis_rmst() is reproducible for the same events", {
    skip_if_not_installed("survival")
    expect_identical(analysis_rmst(.rmst_events()),
        analysis_rmst(.rmst_events()))
})

test_that("analysis_wlr(rho = 0) reproduces analysis_logrank() exactly", {
    skip_if_not_installed("survival")
    ev <- .rmst_events()
    expect_identical(analysis_wlr(ev, rho = 0), analysis_logrank(ev))
    # the default is rho = 0, so the bare call agrees too
    expect_identical(analysis_wlr(ev), analysis_logrank(ev))
})

test_that("analysis_wlr()'s rho changes the test, and p stays a probability", {
    skip_if_not_installed("survival")
    ev <- .rmst_events()
    p0 <- analysis_wlr(ev, rho = 0)[["p"]]
    for (rho in c(-1, 1)) {
        got <- analysis_wlr(ev, rho = rho)
        expect_identical(got[["converged"]], 1)
        expect_gte(got[["p"]], 0)
        expect_lte(got[["p"]], 1)
        expect_false(isTRUE(all.equal(got[["p"]], p0)))
    }
})

test_that("analysis_wlr() is reproducible and reports a failed fit", {
    skip_if_not_installed("survival")
    expect_identical(analysis_wlr(.rmst_events(), rho = 1),
        analysis_wlr(.rmst_events(), rho = 1))
    # survdiff() needs a grouping column; a missing one is reported as a
    # non-converged fit rather than propagating an error upward.
    got <- analysis_wlr(.rmst_events(), group = "not_a_column")
    expect_identical(got[["converged"]], 0)
    expect_true(is.na(got[["p"]]))
})

test_that("a run mixing bare-p and p_<term> analyses rejects on each row's own p", {
    # Regression test. .rbind_fill() gives every result row the union of
    # all analyses' columns, so a run with both analysis_coxph() (p_<term>)
    # and a bare-p analysis leaves `p` present and NA on the Cox rows.
    # Reading the NA there reported reject_rate = 0 for Cox regardless of
    # its own p-values.
    skip_if_not_installed("survival")
    ev <- .rmst_events()
    cox_row <- as.list(analysis_coxph(ev))
    cox_row$p <- NA_real_          # as rbind_fill() would leave it
    cox_row$estimate <- NA_real_
    expect_true(reject_default(cox_row, alpha = 0.05))

    # and the bare-p row still reads its own `p`
    wlr_row <- as.list(analysis_wlr(ev))
    wlr_row$p_armexperimental <- NA_real_
    expect_true(reject_default(wlr_row, alpha = 0.05))

    # an all-NA row is still FALSE, never NA
    expect_false(reject_default(list(p = NA_real_), alpha = 0.05))
})

test_that("power_sim() runs cox, rmst and wlr together on the same replicates", {
    skip_if_not_installed("survival")
    design <- trial_design(
        arms = list(
            .test_arm("comparator", n = 20, end = 12),
            .test_arm("experimental", n = 20, end = 12, IC50 = 6)),
        analyses = list(
            cox = analysis_coxph,
            rmst = analysis_rmst,
            late = function(ev) analysis_wlr(ev, rho = -1)))
    g <- scenario_grid(design, over = list(arm = "experimental",
        field = "param.IC50", values = c(6)), truth = list(c(
            estimate_armexperimental = -0.3)))
    res <- power_sim(g, n_sims = 2, seed = 42, progress = FALSE)

    expect_setequal(unique(res$results$analysis), c("cox", "rmst", "late"))
    expect_true(all(is.na(res$results$error)))
    # RMST's own columns reach the results
    for (cn in c("estimate", "se", "tau")) {
        expect_true(cn %in% names(res$results))
    }
    rmst_rows <- res$results[res$results$analysis == "rmst", ]
    expect_true(all(rmst_rows$se > 0))
    expect_true(all(rmst_rows$tau > 0))

    s <- summary(res)
    expect_identical(nrow(s), 3L)
    expect_setequal(s$analysis, c("cox", "rmst", "late"))
    expect_true(all(s$reject_rate >= 0 & s$reject_rate <= 1))
    expect_true(all(s$n_errors == 0))
    # truth is non-null and non-zero, so this is a power scenario
    expect_true(all(s$oc_label == "power"))
})

test_that("plot_power() draws a ribbon from RMST's own se column", {
    skip_if_not_installed("survival")
    skip_if_not_installed("ggplot2")
    design <- trial_design(
        arms = list(
            .test_arm("comparator", n = 20, end = 12),
            .test_arm("experimental", n = 20, end = 12, IC50 = 6)),
        analyses = list(rmst = analysis_rmst))
    g <- scenario_grid(design, over = list(arm = "experimental",
        field = "param.IC50", values = c(3, 6)))
    res <- power_sim(g, n_sims = 2, seed = 11, progress = FALSE)

    # summary() keeps one row per scenario x analysis; the per-replicate
    # RMST estimate/se are summarised onto it by name, so the explicit
    # se_col path has a real second SE column to point at here.
    s <- summary(res)
    s$rmst_estimate <- c(-1.5, -2.5)
    s$rmst_se <- c(0.4, 0.6)
    p <- plot_power(s, x = "IC50", y = "rmst_estimate", se_col = "rmst_se")
    built <- ggplot2::ggplot_build(p)
    expect_true("GeomRibbon" %in%
        vapply(p$layers, function(l) class(l$geom)[1], ""))
    # the ribbon is estimate +/- 1.96 se, clipped above at 1
    expect_equal(built$data[[1]]$ymin, c(-1.5, -2.5) - 1.96 * c(0.4, 0.6))
})
