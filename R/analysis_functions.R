#' Built-in analysis functions
#'
#' An analysis function turns one replicate's simulated events into a
#' named numeric vector of statistics. Register them through
#' [trial_design()]'s `analyses` argument; [power_sim()] calls each one
#' on every replicate.
#'
#' @section The analysis-function contract:
#' An analysis function is `function(events) -> named numeric`. The
#' engine passes `events` and nothing else, so supply any other option
#' by wrapping the call in a closure:
#'
#' ```
#' analyses = list(
#'   arm    = analysis_coxph,
#'   trend  = function(ev) analysis_coxph(ev, formula = ~ dose),
#'   rmst12 = function(ev) analysis_rmst(ev, tau = 12),
#'   late   = function(ev) analysis_wlr(ev, rho = 1)
#' )
#' ```
#'
#' `events` is whatever [power_sim()] assembles for one replicate: every
#' arm's `sim_tte_ode()` events, row-bound, with `arm` (and, when set,
#' `regimen`, `dose`, and any `covariates` columns) already joined on by
#' the engine. The names of the returned vector become result columns. A
#' `p` or single `p_*` element is what [reject_default()] reads; an
#' `estimate`/`estimate_*` element whose name matches a scenario's
#' `truth` is what [reject_direction()] reads.
#'
#' Every built-in here needs the `survival` package, and says so
#' clearly if it is missing rather than failing cryptically.
#'
#' @section Which direction is a benefit:
#' The built-ins do not agree on the sign of a good result, because they
#' do not estimate the same thing. For a treatment that delays events:
#'
#' | Function | `estimate` is | A benefit is |
#' |---|---|---|
#' | `analysis_coxph()` | a log hazard ratio | **negative** (lower hazard) |
#' | `analysis_aft()` | a log-time coefficient | **positive** (longer times) |
#' | `analysis_rmst()` | a difference in restricted mean survival | **positive** (more event-free time) |
#' | `analysis_milestone()` | a difference in survival at `t` | **positive** (more survivors) |
#'
#' This matters for [reject_direction()], which rejects only when the
#' estimate's sign matches a scenario's declared `truth`. `analysis_aft()`
#' names its terms the same way `analysis_coxph()` does
#' (`estimate_<term>`), so one `truth` will be matched against both, and
#' the sign that is right for one is wrong for the other. Declaring
#' `truth = c(estimate_armexperimental = -0.4)` and registering both
#' analyses in the same run gives a correct rejection rate for the Cox
#' analysis and reports the AFT analysis as never rejecting, which reads
#' as zero power rather than as a mistake.
#'
#' Until `truth` can be declared per analysis, use [reject_default()]
#' when a run mixes estimands, or run each estimand in its own
#' [power_sim()] call with its own `truth`.
#'
#' @param events A data frame (see Details).
#' @param formula A one-sided formula for the right-hand side of
#'   `survival::coxph(survival::Surv(sim_time, sim_status) ~ <formula>,
#'   ...)`. Default `~ arm`. Any column `power_sim()` attached to
#'   `events` can appear here: `~ regimen`, `~ dose` (only when the arm
#'   declared one), `~ dose + age`, `~ arm * sex`, and so on. For a
#'   design with more than two arms, `~ arm` (with `arm` as a factor
#'   levelled in the design's own arm order -- see [trial_design()])
#'   gives `k - 1` contrasts against the first arm.
#' @param time_var,status_var Column names in `events` for
#'   `survival::Surv()`. Defaults match `sim_tte_ode()`'s own output
#'   (`"sim_time"`, `"sim_status"`).
#' @param rho Fleming-Harrington weight exponent for
#'   `analysis_wlr()`, passed to `survival::survdiff()`. `rho = 0`
#'   (default) is the unweighted log-rank test; `rho > 0` weights early
#'   events more heavily, `rho < 0` weights late events more heavily,
#'   which is the case of interest when a PK/PD hazard separates late
#'   (drug accumulation) rather than immediately.
#' @param tau For `analysis_rmst()`: the horizon to restrict the mean
#'   survival time to. `NULL` (default) uses the largest horizon valid
#'   in both arms, `min` over arms of that arm's last observed time,
#'   which is the standard RMST truncation and varies from replicate to
#'   replicate (the returned `tau` records which value was used). A
#'   `tau` larger than that is an error rather than a silent
#'   extrapolation beyond one arm's data.
#' @param t For `analysis_milestone()`: the landmark time to compare
#'   survival at. Required, with no default, since a milestone is
#'   prespecified rather than read off the data. As with `tau`, a `t`
#'   beyond the follow-up of either arm is an error.
#' @param dist For `analysis_aft()`: the parametric survival
#'   distribution, passed to `survival::survreg()`. Default `"weibull"`.
#' @param ... Passed on to `survival::coxph()`, `survival::survdiff()`,
#'   `survival::survfit()` or `survival::survreg()` respectively.
#'
#' @return A named numeric vector.
#'
#'   `analysis_coxph()`: for every term `coxph()` fits (named by
#'   `coxph()`'s own term/dummy-level name) `estimate_<term>` (log-HR),
#'   `se_<term>`, `p_<term>`, `hr_<term>`, `hr_lo_<term>`,
#'   `hr_hi_<term>`; plus `converged`.
#'
#'   `analysis_logrank()` and `analysis_wlr()`: `p` and `converged`.
#'
#'   `analysis_rmst()`: `estimate` (the RMST difference, second arm
#'   minus first), `se`, `p` (two-sided z-test of `estimate / se`),
#'   `tau` (the horizon used) and `converged`.
#'
#'   `analysis_milestone()`: `estimate` (the difference in survival at
#'   `t`, second arm minus first), `se` (from the two Greenwood standard
#'   errors), `p`, `t` and `converged`.
#'
#'   `analysis_aft()`: per fitted term, `estimate_<term>` (the
#'   coefficient on survreg's log-time scale, so `0` is no effect and
#'   **positive is longer survival**), `se_<term>`, `p_<term>`; plus
#'   `converged`. The intercept and scale parameter are not reported.
#'   See "Which direction is a benefit" above before declaring a `truth`
#'   for this analysis.
#'
#'   `converged` is `1` when the fit succeeded and `0` otherwise, with
#'   the other elements absent or `NA`.
#' @examples
#' \donttest{
#' comparator <- arm(label = "comparator", n = 60, model = "irm1_hazard",
#'   end = 24, param = list(CL = 2, V2 = 20, KA = 1, KIN = 1, KOUT = 0.5,
#'     IC50 = 1, IMAX = 0.9, H0 = 0.15))
#' experimental <- arm(label = "experimental", n = 60, model = "irm1_hazard",
#'   end = 24, param = list(CL = 2, V2 = 20, KA = 1, KIN = 1, KOUT = 0.5,
#'     IC50 = 3, IMAX = 0.9, H0 = 0.15))
#' events <- rbind(
#'   cbind(simtte::sim_tte_ode(comparator$model, param = comparator$param,
#'     n = comparator$n, end = comparator$end, seed = 1)$events,
#'     arm = "comparator"),
#'   cbind(simtte::sim_tte_ode(experimental$model, param = experimental$param,
#'     n = experimental$n, end = experimental$end, seed = 2)$events,
#'     arm = "experimental")
#' )
#' analysis_coxph(events)
#' analysis_logrank(events)
#' # Weighted towards late events, where a PK/PD hazard often separates:
#' analysis_wlr(events, rho = -1)
#' # RMST difference to the largest horizon both arms support:
#' analysis_rmst(events)
#' # ... or to a horizon you choose:
#' analysis_rmst(events, tau = 12)
#' # Survival difference at a prespecified landmark:
#' analysis_milestone(events, t = 12)
#'
#' # The acceleration factor, on survreg's log-time scale. Note the sign
#' # runs the opposite way to the Cox log hazard ratio above: here the
#' # experimental arm having a *higher* IC50 (less drug effect, so events
#' # sooner) shows up as a negative Cox estimate and a positive AFT one.
#' cox <- analysis_coxph(events)
#' aft <- analysis_aft(events)
#' c(cox = cox[["estimate_armexperimental"]],
#'   aft = aft[["estimate_armexperimental"]])
#' }
#' @seealso [trial_design()] (where an analysis function is registered),
#'   [reject_default()], [reject_direction()]
#' @name analysis_functions
NULL

#' @rdname analysis_functions
#' @export
analysis_coxph <- function(events, formula = ~arm, time_var = "sim_time",
    status_var = "sim_status", ...) {
    .require_survival("analysis_coxph")
    rhs <- .formula_rhs_string(formula)
    surv_formula <- stats::as.formula(paste0("survival::Surv(", time_var,
        ", ", status_var, ") ~ ", rhs))

    fit <- tryCatch(survival::coxph(surv_formula, data = events, ...),
        error = function(e) e)
    if (inherits(fit, "error")) {
        return(c(converged = 0))
    }
    s <- summary(fit)
    cm <- s$coefficients
    ci <- s$conf.int
    tn <- rownames(cm)
    out <- c(
        stats::setNames(cm[, "coef"], paste0("estimate_", tn)),
        stats::setNames(cm[, "se(coef)"], paste0("se_", tn)),
        stats::setNames(cm[, "Pr(>|z|)"], paste0("p_", tn)),
        stats::setNames(ci[, "exp(coef)"], paste0("hr_", tn)),
        stats::setNames(ci[, "lower .95"], paste0("hr_lo_", tn)),
        stats::setNames(ci[, "upper .95"], paste0("hr_hi_", tn))
    )
    c(out, converged = 1)
}

#' @rdname analysis_functions
#' @param group Column name in `events` defining the groups compared.
#'   Default `"arm"`.
#' @export
analysis_logrank <- function(events, group = "arm", time_var = "sim_time",
    status_var = "sim_status", ...) {
    # The unweighted log-rank is the rho = 0 case of the weighted test.
    analysis_wlr(events, rho = 0, group = group, time_var = time_var,
        status_var = status_var, ...)
}

#' @rdname analysis_functions
#' @export
analysis_wlr <- function(events, rho = 0, group = "arm",
    time_var = "sim_time", status_var = "sim_status", ...) {
    .require_survival("analysis_wlr")
    f <- stats::as.formula(paste0("survival::Surv(", time_var, ", ",
        status_var, ") ~ ", group))
    fit <- tryCatch(survival::survdiff(f, data = events, rho = rho, ...),
        error = function(e) e)
    if (inherits(fit, "error")) {
        return(c(p = NA_real_, converged = 0))
    }
    p <- stats::pchisq(fit$chisq, df = length(fit$n) - 1, lower.tail = FALSE)
    c(p = unname(p), converged = 1)
}

#' @rdname analysis_functions
#' @export
analysis_rmst <- function(events, tau = NULL, group = "arm",
    time_var = "sim_time", status_var = "sim_status", ...) {
    .require_survival("analysis_rmst")
    g <- .two_group_factor(events, group, "analysis_rmst")
    events[[group]] <- g
    tau <- .check_horizon(tau, events[[time_var]], g, "tau")

    f <- .surv_formula(time_var, status_var, group)
    tab <- tryCatch(
        summary(survival::survfit(f, data = events, ...),
            rmean = tau)$table,
        error = function(e) e)
    if (inherits(tab, "error")) {
        return(c(tau = tau, converged = 0))
    }

    # survival computes the restricted mean and its standard error per
    # stratum; the difference's SE is the root of the sum of variances,
    # the two arms being independent samples. Rows are in factor-level
    # order, so row 1 is the reference arm.
    est <- tab[2L, "rmean"] - tab[1L, "rmean"]
    se <- sqrt(tab[1L, "se(rmean)"]^2 + tab[2L, "se(rmean)"]^2)
    if (!is.finite(est) || !is.finite(se) || se <= 0) {
        return(c(tau = tau, converged = 0))
    }
    c(estimate = unname(est), se = unname(se),
        p = 2 * stats::pnorm(-abs(unname(est / se))),
        tau = tau, converged = 1)
}

#' @rdname analysis_functions
#' @export
analysis_milestone <- function(events, t, group = "arm",
    time_var = "sim_time", status_var = "sim_status", ...) {
    .require_survival("analysis_milestone")
    if (missing(t) || is.null(t)) {
        stop("`t` must be given: the landmark time to compare survival at. ",
            "There is no sensible default -- a milestone is prespecified.",
            call. = FALSE)
    }
    g <- .two_group_factor(events, group, "analysis_milestone")
    events[[group]] <- g
    t <- .check_horizon(t, events[[time_var]], g, "t")

    f <- .surv_formula(time_var, status_var, group)
    s <- tryCatch(
        summary(survival::survfit(f, data = events, ...), times = t),
        error = function(e) e)
    # survival drops a stratum whose follow-up ends before `t` rather
    # than reporting it, so a short return is a failed read, not a zero.
    if (inherits(s, "error") || length(s$surv) != 2L) {
        return(c(t = t, converged = 0))
    }

    # summary()'s own std.err is on the survival-probability scale (the
    # Greenwood standard error of S(t)), which is the scale of the
    # difference being formed here.
    est <- s$surv[2L] - s$surv[1L]
    se <- sqrt(s$std.err[1L]^2 + s$std.err[2L]^2)
    if (!is.finite(est) || !is.finite(se) || se <= 0) {
        return(c(t = t, converged = 0))
    }
    c(estimate = unname(est), se = unname(se),
        p = 2 * stats::pnorm(-abs(unname(est / se))),
        t = t, converged = 1)
}

#' @rdname analysis_functions
#' @export
analysis_aft <- function(events, dist = "weibull", group = "arm",
    time_var = "sim_time", status_var = "sim_status", ...) {
    .require_survival("analysis_aft")
    f <- .surv_formula(time_var, status_var, group)
    fit <- tryCatch(
        survival::survreg(f, data = events, dist = dist, ...),
        error = function(e) e)
    if (inherits(fit, "error")) {
        return(c(converged = 0))
    }
    tab <- summary(fit)$table
    # The intercept and the scale parameter are nuisance terms here: the
    # estimand is the group coefficient.
    terms <- setdiff(rownames(tab), c("(Intercept)", "Log(scale)"))
    if (!length(terms) || any(!is.finite(tab[terms, "Std. Error"]))) {
        return(c(converged = 0))
    }
    out <- c(
        stats::setNames(tab[terms, "Value"], paste0("estimate_", terms)),
        stats::setNames(tab[terms, "Std. Error"], paste0("se_", terms)),
        stats::setNames(tab[terms, "p"], paste0("p_", terms))
    )
    c(out, converged = 1)
}

.surv_formula <- function(time_var, status_var, rhs) {
    stats::as.formula(paste0("survival::Surv(", time_var, ", ", status_var,
        ") ~ ", rhs))
}

# A two-arm difference needs a reference, so these analyses take exactly
# two groups: a k-arm design is served by registering one closure per
# contrast rather than by emitting k - 1 columns here.
.two_group_factor <- function(events, group, caller) {
    if (!group %in% names(events)) {
        stop(caller, "(): '", group, "' is not a column of `events`.",
            call. = FALSE)
    }
    g <- events[[group]]
    g <- if (is.factor(g)) droplevels(g) else factor(g)
    if (nlevels(g) != 2L) {
        stop(caller, "() compares exactly two groups; '", group,
            "' has ", nlevels(g), " (", paste(levels(g), collapse = ", "),
            "). For a design with more arms, register one analysis per ",
            "contrast, each subsetting `events` to its own two arms.",
            call. = FALSE)
    }
    g
}

# The largest horizon both arms support. Beyond it the shorter arm's
# Kaplan-Meier curve is only carried flat (or dropped entirely), which
# survival does silently, so an over-long horizon is refused here. `arg`
# names the argument for the message, since callers spell it differently.
.check_horizon <- function(value, time, g, arg) {
    max_valid <- min(vapply(split(time, g), max, numeric(1)))
    if (is.null(value)) {
        return(max_valid)
    }
    if (!is.numeric(value) || length(value) != 1L || !is.finite(value) ||
        value <= 0) {
        stop("`", arg, "` must be a single positive number.", call. = FALSE)
    }
    if (value > max_valid) {
        stop("`", arg, "` (", value, ") is beyond the last observed time ",
            "in at least one arm (", max_valid, "); the Kaplan-Meier ",
            "curve would extrapolate there. Lower `", arg, "` to ",
            max_valid, " or less.", call. = FALSE)
    }
    value
}

.require_survival <- function(caller) {
    if (!requireNamespace("survival", quietly = TRUE)) {
        stop(caller, "() needs the 'survival' package. Install it with ",
            "install.packages(\"survival\").", call. = FALSE)
    }
}

.formula_rhs_string <- function(formula) {
    if (!inherits(formula, "formula") || length(formula) != 2L) {
        stop("`formula` must be one-sided, e.g. ~ arm or ~ dose + age.",
            call. = FALSE)
    }
    paste(deparse(formula[[2]]), collapse = " ")
}
