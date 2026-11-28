test_that("reject_default() uses a plain 'p' column when present", {
    expect_true(reject_default(list(p = 0.01), alpha = 0.05))
    expect_false(reject_default(list(p = 0.5), alpha = 0.05))
    expect_false(reject_default(list(p = NA_real_), alpha = 0.05))
})

test_that("reject_default() auto-detects a single p_* column", {
    row <- list(p_armexperimental = 0.01, converged = 1)
    expect_true(reject_default(row))
    row2 <- list(p_armexperimental = 0.5, converged = 1)
    expect_false(reject_default(row2))
})

test_that("reject_default() errors on an ambiguous p_* column set", {
    row <- list(p_armlow = 0.01, p_armhigh = 0.2)
    expect_error(reject_default(row), "Cannot auto-detect")
    expect_true(reject_default(row, p_col = "p_armlow"))
})

test_that("reject_direction() requires both a small p and the right sign", {
    truth <- c(estimate_armexperimental = -0.5)
    right_sign <- list(p_armexperimental = 0.01,
        estimate_armexperimental = -0.3)
    wrong_sign <- list(p_armexperimental = 0.01,
        estimate_armexperimental = 0.3)
    big_p <- list(p_armexperimental = 0.5, estimate_armexperimental = -0.3)

    expect_true(reject_direction(right_sign, truth = truth))
    expect_false(reject_direction(wrong_sign, truth = truth))
    expect_false(reject_direction(big_p, truth = truth))
})

test_that("reject_direction() is FALSE, not an error, with no truth", {
    row <- list(p_armexperimental = 0.01, estimate_armexperimental = -0.3)
    expect_false(reject_direction(row, truth = NULL))
})

test_that("reject_direction() refuses a truth naming another analysis's estimate", {
    # A run mixing analyses gives every row the union of their columns.
    # This row reported `estimate`; `truth` names the column some other
    # analysis reported, and treating that as "no rejection" would report
    # zero power for this whole analysis.
    row <- list(analysis = "rmst", estimate = 3.2, p = 0.004,
        estimate_armexperimental = NA_real_, p_armexperimental = NA_real_)
    expect_error(
        reject_direction(row, truth = c(estimate_armexperimental = -0.5)),
        "did not report")
    # the message names the analysis and what it did report instead
    expect_error(
        reject_direction(row, truth = c(estimate_armexperimental = -0.5)),
        "rmst")

    # Its own truth works normally.
    expect_true(reject_direction(row, truth = c(estimate = 2)))
})

test_that("reject_direction() stays FALSE when a fit reported no estimate", {
    # Nothing to check a direction against: a failed fit, not a naming
    # mismatch, so this is the documented FALSE rather than an error.
    failed <- list(analysis = "cox", estimate_armexperimental = NA_real_,
        p_armexperimental = NA_real_, estimate = NA_real_, p = NA_real_)
    expect_false(reject_direction(failed,
        truth = c(estimate_armexperimental = -0.5)))

    # A log-rank row reports no estimate at all, so direction-aware
    # rejection cannot apply to it and must not error either.
    logrank_row <- list(analysis = "logrank", p = 0.01,
        estimate_armexperimental = NA_real_)
    expect_false(reject_direction(logrank_row,
        truth = c(estimate_armexperimental = -0.5)))
})
