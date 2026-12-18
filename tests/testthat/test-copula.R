######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Copula Configuration ####

test_that("Default copula configuration is valid", {

    config = .anon_copula_config()

    expect_equal(
        config$min_complete,
        10
    )

    expect_identical(
        config$matrix_use,
        "pairwise.complete.obs"
    )

    expect_equal(
        config$min_eigenvalue,
        1e-6
    )

    expect_true(
        config$regularise
    )

    expect_identical(
        config$on_failure,
        "omit"
    )
})


test_that("Invalid copula configurations are rejected", {

    expect_error(
        .anon_copula_config(min_complete = 2)
    )

    expect_error(
        .anon_copula_config(matrix_use = "invalid")
    )

    expect_error(
        .anon_copula_config(min_eigenvalue = 0)
    )

    expect_error(
        .anon_copula_config(min_eigenvalue = 2)
    )

    expect_error(
        .anon_copula_config(regularise = NA)
    )

    expect_error(
        .anon_copula_config(on_failure = "invalid")
    )
})


#### 2. Rank-Based Pseudo-Observations ####

test_that("Pseudo-observations are computed correctly", {

    x = c(1, 2, 3, 4)

    expect_equal(
        .anon_copula_pseudo_observations(x),
        c(
            0.125,
            0.375,
            0.625,
            0.875
        )
    )
})


test_that("Ties use average ranks", {

    x = c(
        1, 1, 3, 4
    )

    expect_equal(
        .anon_copula_pseudo_observations(x),
        c(
            0.25,
            0.25,
            0.625,
            0.875
        )
    )
})


test_that("Missing and infinite values are excluded from ranking", {

    x = c(
        1, NA, 2, Inf, 3
    )

    expect_equal(
        .anon_copula_pseudo_observations(x),
        c(
            0.5 / 3,
            NA,
            1.5 / 3,
            NA,
            2.5 / 3
        )
    )
})


test_that("Pseudo-observations remain strictly inside the unit interval", {

    result =
        .anon_copula_pseudo_observations(
            1:100
        )

    expect_true(
        all(result > 0)
    )

    expect_true(
        all(result < 1)
    )
})


#### 3. Gaussian Normal Scores ####

test_that("Gaussian rank transformations are correctly calculated", {

    x = c(
        1, 2, 3, 4
    )

    expected = stats::qnorm(
        c(
            0.125,
            0.375,
            0.625,
            0.875
        )
    )

    expect_equal(
        .anon_copula_normal_scores(x),
        expected
    )
})


test_that("Monotonic transformations retain identical normal scores", {

    x = seq_len(100)

    expect_equal(
        .anon_copula_normal_scores(x),
        .anon_copula_normal_scores(
            x^2
        )
    )

    expect_equal(
        .anon_copula_normal_scores(x),
        .anon_copula_normal_scores(
            log(x)
        )
    )
})


test_that("Missing normal scores remain missing", {

    x = c(
        1, 2, NA, Inf, 3
    )

    result =
        .anon_copula_normal_scores(x)

    expect_true(
        is.na(result[3])
    )

    expect_true(
        is.na(result[4])
    )

    expect_true(
        all(
            is.finite(
                result[c(1, 2, 5)]
            )
        )
    )
})


#### 4. Copula Matrix Preparation ####

test_that("Pairwise copula preparation retains available observations", {

    data = data.frame(
        x = c(1:10, NA),
        y = c(NA, 1:10)
    )

    result = .anon_copula_matrix(
        data,
        config = .anon_copula_config(
            min_complete = 3
        )
    )

    expect_equal(
        dim(result$scores),
        c(11, 2)
    )

    expect_equal(
        result$n_total,
        11
    )

    expect_equal(
        result$n_complete,
        9
    )

    expect_identical(
        result$variables,
        c("x", "y")
    )
})


test_that("Complete-case copula preparation uses common observations", {

    data = data.frame(
        x = c(1:10, NA),
        y = c(NA, 1:10)
    )

    result = .anon_copula_matrix(
        data,

        config = .anon_copula_config(
            min_complete = 3,
            matrix_use = "complete.obs"
        )
    )

    expect_equal(
        dim(result$scores),
        c(9, 2)
    )

    expect_equal(
        result$n_complete,
        9
    )

    expect_false(
        anyNA(result$scores)
    )
})


test_that("Non-numerical copula inputs are rejected", {

    expect_error(
        .anon_copula_matrix(
            data.frame(
                x = c("A", "B", "C")
            )
        )
    )
})


#### 5. Latent Correlation Estimation ####

test_that("Normal-score correlation agrees with base R", {

    data = data.frame(
        x = c(1, 2, 3, 4, 5),
        y = c(2, 4, 3, 8, 10)
    )

    prepared = .anon_copula_matrix(
        data,
        config = .anon_copula_config(
            min_complete = 3
        )
    )

    result = .anon_copula_correlation(
        prepared$scores,
        min_complete = 3
    )

    expect_equal(
        result$correlation,
        stats::cor(prepared$scores)
    )

    expect_equal(
        unname(result$sample_sizes),
        matrix(5, 2, 2)
    )
})


test_that("Insufficient pairwise observations are reported as undefined", {

    scores = cbind(
        x = c(1, 2, 3, NA, NA),
        y = c(NA, NA, 1, 2, 3)
    )

    result = .anon_copula_correlation(
        scores,
        min_complete = 3
    )

    expect_true(
        is.na(
            result$correlation["x", "y"]
        )
    )

    expect_equal(
        result$sample_sizes["x", "y"],
        1
    )
})


test_that("Constant variables produce undefined latent correlations", {

    scores = cbind(
        x = 1:10,
        y = rep(1, 10)
    )

    result = .anon_copula_correlation(
        scores,
        min_complete = 3
    )

    expect_true(
        is.na(
            result$correlation["x", "y"]
        )
    )

    expect_true(
        is.na(
            result$correlation["y", "y"]
        )
    )
})


#### 6. Matrix Regularisation ####

###### 6.1. Positive-Definite Correlations ####

test_that("Valid positive-definite matrices remain unchanged", {

    correlation = matrix(
        c(
            1, 0.6,
            0.6, 1
        ),
        nrow = 2
    )

    result =
        .anon_copula_regularise(
            correlation
        )

    expect_true(
        result$available
    )

    expect_false(
        result$regularised
    )

    expect_equal(
        result$shrinkage,
        0
    )

    expect_equal(
        result$correlation,
        correlation
    )

    expect_identical(
        result$status,
        "unchanged"
    )
})


###### 6.2. Singular Correlations ####

test_that("Singular correlation matrices are regularised", {

    correlation = matrix(
        1,
        nrow = 3,
        ncol = 3
    )

    result =
        .anon_copula_regularise(
            correlation
        )

    expect_true(
        result$available
    )

    expect_true(
        result$regularised
    )

    expect_gt(
        result$minimum_eigenvalue_after,
        0
    )

    expect_equal(
        diag(result$correlation),
        rep(1, 3)
    )

    expect_silent(
        chol(result$correlation)
    )
})


###### 6.3. Indefinite Correlations ####

test_that("Indefinite matrices receive controlled regularisation", {

    correlation = matrix(
        c(
            1, 0.9, 0.9,
            0.9, 1, -0.9,
            0.9, -0.9, 1
        ),
        nrow = 3
    )

    result =
        .anon_copula_regularise(
            correlation
        )

    expect_true(result$available)

    expect_true(result$regularised)

    expect_lt(
        result$minimum_eigenvalue_before,
        0
    )

    expect_gt(
        result$minimum_eigenvalue_after,
        0
    )

    expect_gt(
        result$shrinkage,
        0
    )

    expect_lt(
        result$shrinkage,
        1
    )

    expect_gt(
        result$maximum_adjustment,
        0
    )
})


test_that("Regularisation can be disabled", {

    correlation = matrix(
        1,
        nrow = 2,
        ncol = 2
    )

    result =
        .anon_copula_regularise(
            correlation,

            config = .anon_copula_config(
                regularise = FALSE
            )
        )

    expect_false(result$available)

    expect_identical(
        result$status,
        "regularisation_required"
    )

    expect_null(
        result$correlation
    )
})


###### 6.4. Invalid Correlation Matrices ####

test_that("Invalid matrices are explicitly rejected", {

    result = .anon_copula_regularise(
        matrix(
            c(1, NA, NA, 1),
            nrow = 2
        )
    )

    expect_identical(
        result$status,
        "undefined_correlations"
    )

    expect_false(
        result$available
    )

    result = .anon_copula_regularise(
        matrix(
            c(1, 0.5, 0.8, 1),
            nrow = 2
        )
    )

    expect_identical(
        result$status,
        "non_symmetric_matrix"
    )

    result = .anon_copula_regularise(
        matrix(1, 2, 3)
    )

    expect_identical(
        result$status,
        "invalid_matrix"
    )
})


#### 7. Gaussian Copula Fitting ####

test_that("Gaussian copula fitting returns the expected structure", {

    data = data.frame(
        x = seq_len(100),
        y = seq_len(100)^2
    )

    fitted = .anon_fit_copula(data)

    expect_s3_class(
        fitted,
        "anonymiser_gaussian_copula"
    )

    expect_true(fitted$fitted)

    expect_identical(
        fitted$model,
        "gaussian_copula"
    )

    expect_equal(
        fitted$correlation_raw["x", "y"],
        1
    )

    expect_equal(
        fitted$n_complete,
        100
    )

    expect_true(
        fitted$regularisation$regularised
    )
})


test_that("Undefined dependence does not produce a fitted copula", {

    data = data.frame(
        x = 1:100,
        y = rep(1, 100)
    )

    fitted = .anon_fit_copula(data)

    expect_false(fitted$fitted)

    expect_identical(
        fitted$status,
        "undefined_correlations"
    )

    expect_null(
        fitted$correlation
    )
})


#### 8. Multivariate Gaussian Generation ####

test_that("Gaussian draws recover the target covariance structure", {

    correlation = matrix(
        c(
            1, 0.7,
            0.7, 1
        ),
        nrow = 2
    )

    latent = .anon_copula_draw_latent(
        n = 20000,
        correlation = correlation,
        seed = 123
    )

    expect_equal(
        dim(latent),
        c(20000, 2)
    )

    expect_lt(
        max(
            abs(colMeans(latent))
        ),
        0.05
    )

    expect_lt(
        max(
            abs(
                stats::cov(latent) -
                    correlation
            )
        ),
        0.05
    )
})


test_that("Joint Gaussian draws are reproducible", {

    correlation = matrix(
        c(
            1, 0.5,
            0.5, 1
        ),
        nrow = 2
    )

    first = .anon_copula_draw_latent(
        100,
        correlation,
        seed = 123
    )

    second = .anon_copula_draw_latent(
        100,
        correlation,
        seed = 123
    )

    expect_identical(
        first,
        second
    )
})


#### 9. Uniform Transformation ####

test_that("Latent normal values are transformed to probabilities", {

    z = c(
        -2, -1, 0, 1, 2
    )

    expect_equal(
        .anon_copula_latent_to_uniform(z),
        stats::pnorm(z)
    )
})


test_that("Extreme probabilities are protected from exact boundaries", {

    result = .anon_copula_latent_to_uniform(
        c(-1000, 1000)
    )

    expect_true(
        all(result > 0)
    )

    expect_true(
        all(result < 1)
    )
})


#### 10. Copula Probability Generation ####

test_that("Fitted copulas generate joint uniform probabilities", {

    data = data.frame(
        x = seq_len(100),
        y = seq_len(100)^2
    )

    fitted = .anon_fit_copula(data)

    result = .anon_generate_copula(
        fitted,
        n = 500,
        seed = 123
    )

    expect_true(result$generated)

    expect_equal(
        dim(result$probabilities),
        c(500, 2)
    )

    expect_true(
        all(
            result$probabilities > 0 &
                result$probabilities < 1
        )
    )

    expect_identical(
        colnames(result$probabilities),
        c("x", "y")
    )

    expect_gt(
        stats::cor(
            result$probabilities[, "x"],
            result$probabilities[, "y"]
        ),
        0.95
    )
})


#### 11. Copula Privacy Metadata ####

test_that("Fitted copulas do not retain original or latent observations", {

    fitted = .anon_fit_copula(
        data.frame(
            x = 1:100,
            y = (1:100)^2
        )
    )

    expect_false(
        "data" %in% names(fitted)
    )

    expect_false(
        "scores" %in% names(fitted)
    )

    expect_true(
        fitted$privacy$local_only
    )

    expect_false(
        fitted$privacy$raw_observations_retained
    )

    expect_false(
        fitted$privacy$latent_observations_retained
    )

    expect_false(
        fitted$privacy$differential_privacy
    )

    expect_false(
        fitted$privacy$safe_for_external_release
    )
})