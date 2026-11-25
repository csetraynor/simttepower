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
#' @param ... Passed on to `survival::coxph()`, `survival::survdiff()`
#'   or `survival::survfit()` respectively.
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
    g <- .rmst_two_groups(events, group)
    events[[group]] <- g
    tau <- .rmst_tau(tau, events[[time_var]], g)

    f <- stats::as.formula(paste0("survival::Surv(", time_var, ", ",
        status_var, ") ~ ", group))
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

# analysis_rmst() compares exactly two arms: the difference needs a
# reference, and a k-arm design is served by registering one closure per
# contrast rather than by emitting k - 1 columns here.
.rmst_two_groups <- function(events, group) {
    if (!group %in% names(events)) {
        stop("analysis_rmst(): '", group, "' is not a column of `events`.",
            call. = FALSE)
    }
    g <- events[[group]]
    g <- if (is.factor(g)) droplevels(g) else factor(g)
    if (nlevels(g) != 2L) {
        stop("analysis_rmst() compares exactly two groups; '", group,
            "' has ", nlevels(g), " (", paste(levels(g), collapse = ", "),
            "). For a design with more arms, register one analysis per ",
            "contrast, each subsetting `events` to its own two arms.",
            call. = FALSE)
    }
    g
}

# The largest horizon both arms support. Beyond it the shorter arm's
# Kaplan-Meier curve is only carried flat, which survival does silently,
# so an over-long tau is refused here instead.
.rmst_tau <- function(tau, time, g) {
    tau_max <- min(vapply(split(time, g), max, numeric(1)))
    if (is.null(tau)) {
        return(tau_max)
    }
    if (!is.numeric(tau) || length(tau) != 1L || !is.finite(tau) || tau <= 0) {
        stop("`tau` must be a single positive number, or NULL.", call. = FALSE)
    }
    if (tau > tau_max) {
        stop("`tau` (", tau, ") is beyond the last observed time in at ",
            "least one arm (", tau_max, "); the restricted mean would ",
            "extrapolate there. Lower `tau` to ", tau_max, " or less.",
            call. = FALSE)
    }
    tau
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
