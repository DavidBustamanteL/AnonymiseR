######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Categorical Configuration ####

test_that("Default categorical configuration is valid", {

    config = .anon_categorical_config()

    expect_equal(config$prior, 1)

    expect_equal(config$min_count, 5)

    expect_equal(config$max_categories, 50)

    expect_identical(
        config$probabilities,
        "posterior_draw"
    )

    expect_false(config$allow_constant)

    expect_identical(
        config$on_failure,
        "omit"
    )
})


test_that("Invalid categorical configurations are rejected", {

    expect_error(
        .anon_categorical_config(prior = 0)
    )

    expect_error(
        .anon_categorical_config(prior = -1)
    )

    expect_error(
        .anon_categorical_config(min_count = 0)
    )

    expect_error(
        .anon_categorical_config(max_categories = 1)
    )

    expect_error(
        .anon_categorical_config(
            probabilities = "invalid"
        )
    )

    expect_error(
        .anon_categorical_config(
            allow_constant = NA
        )
    )

    expect_error(
        .anon_categorical_config(
            on_failure = "invalid"
        )
    )
})


#### 2. Dirichlet Parameter Validation ####

test_that("Dirichlet concentration parameters are validated", {

    expect_silent(
        .anon_dirichlet_validate_alpha(
            c(1, 2, 3)
        )
    )

    invalid = list(
        numeric(0),
        c(0, 1),
        c(-1, 2),
        c(NA, 2),
        c(Inf, 2),
        c("A", "B")
    )

    for (alpha in invalid) {

        expect_error(
            .anon_dirichlet_validate_alpha(alpha)
        )
    }
})


#### 3. Dirichlet Prior and Posterior ####

test_that("Symmetric Dirichlet priors are correctly constructed", {

    expect_equal(
        .anon_dirichlet_prior(
            prior = 1,
            k = 3
        ),
        c(1, 1, 1)
    )

    expect_equal(
        .anon_dirichlet_prior(
            prior = 0.5,
            k = 3
        ),
        c(0.5, 0.5, 0.5)
    )
})


test_that("Asymmetric Dirichlet priors are supported", {

    expect_equal(
        .anon_dirichlet_prior(
            prior = c(1, 2, 3),
            k = 3
        ),
        c(1, 2, 3)
    )

    expect_error(
        .anon_dirichlet_prior(
            prior = c(1, 2),
            k = 3
        )
    )
})


test_that("Posterior parameters are correctly updated", {

    counts = c(500, 300, 200)

    expect_equal(
        .anon_dirichlet_posterior(
            counts,
            prior = 1
        ),
        c(501, 301, 201)
    )

    expect_equal(
        .anon_dirichlet_posterior(
            counts,
            prior = c(2, 3, 4)
        ),
        c(502, 303, 204)
    )
})


test_that("Invalid category counts are rejected", {

    invalid = list(
        c(-1, 2),
        c(1.5, 2),
        c(NA, 2),
        c(Inf, 2),
        numeric(0)
    )

    for (counts in invalid) {

        expect_error(
            .anon_dirichlet_posterior(counts)
        )
    }
})


#### 4. Dirichlet Theoretical Moments ####

test_that("Dirichlet expected probabilities are correct", {

    alpha = c(2, 3, 5)

    expect_equal(
        .anon_dirichlet_mean(alpha),
        c(0.2, 0.3, 0.5)
    )

    expect_equal(
        sum(.anon_dirichlet_mean(alpha)),
        1
    )
})


test_that("Dirichlet variance is correctly calculated", {

    alpha = c(2, 3, 5)

    expected =
        alpha *
        (sum(alpha) - alpha) /
        (
            sum(alpha)^2 *
                (sum(alpha) + 1)
        )

    expect_equal(
        .anon_dirichlet_variance(alpha),
        expected
    )
})


test_that("Dirichlet covariance is correctly calculated", {

    alpha = c(2, 3, 5)

    result = .anon_dirichlet_covariance(alpha)

    expect_true(
        isSymmetric(result)
    )

    expect_equal(
        diag(result),
        .anon_dirichlet_variance(alpha)
    )

    expect_equal(
        unname(rowSums(result)),
        rep(0, 3),
        tolerance = 1e-12
    )

    expect_lt(
        result[1, 2],
        0
    )
})


#### 5. Dirichlet Random Generation ####

test_that("Dirichlet generation respects simplex constraints", {

    result = .anon_dirichlet_draw(
        n = 1000,
        alpha = c(2, 3, 5),
        seed = 123
    )

    expect_true(
        is.matrix(result)
    )

    expect_equal(
        dim(result),
        c(1000, 3)
    )

    expect_true(
        all(result > 0)
    )

    expect_true(
        all(result < 1)
    )

    expect_equal(
        rowSums(result),
        rep(1, 1000),
        tolerance = 1e-12
    )
})


test_that("Dirichlet generation recovers theoretical moments", {

    alpha = c(2, 3, 5)

    result = .anon_dirichlet_draw(
        n = 20000,
        alpha = alpha,
        seed = 123
    )

    theoretical_mean =
        .anon_dirichlet_mean(alpha)

    theoretical_covariance =
        .anon_dirichlet_covariance(alpha)

    empirical_mean =
        colMeans(result)

    empirical_covariance =
        stats::cov(result)

    expect_lt(
        max(
            abs(
                empirical_mean -
                    theoretical_mean
            )
        ),
        0.01
    )

    expect_lt(
        max(
            abs(
                empirical_covariance -
                    theoretical_covariance
            )
        ),
        0.001
    )
})


test_that("Dirichlet generation is reproducible", {

    first = .anon_dirichlet_draw(
        100,
        c(2, 3, 5),
        seed = 123
    )

    second = .anon_dirichlet_draw(
        100,
        c(2, 3, 5),
        seed = 123
    )

    expect_identical(
        first,
        second
    )
})


test_that("Single-component Dirichlet generation is deterministic", {

    expect_equal(
        .anon_dirichlet_draw(
            n = 10,
            alpha = 2
        ),
        matrix(
            1,
            nrow = 10,
            ncol = 1
        )
    )
})


#### 6. Dirichlet-Multinomial Generation ####

test_that("Dirichlet-Multinomial counts sum to the requested sample size", {

    counts = .anon_dirichlet_multinomial_draw(
        n = 500,
        alpha = c(100, 50, 25),
        seed = 123
    )

    expect_length(
        counts,
        3
    )

    expect_equal(
        sum(counts),
        500
    )

    expect_true(
        all(counts >= 0)
    )

    expect_true(
        all(counts == floor(counts))
    )
})


#### 7. Categorical Extraction ####

test_that("Factor categories follow declared ordering", {

    x = factor(
        c("B", "A", "B", NA),
        levels = c("A", "B", "C")
    )

    result = .anon_categorical_extract(
        x,
        "nominal"
    )

    expect_identical(
        result$labels,
        c("A", "B")
    )

    expect_equal(
        result$counts,
        c(1, 2)
    )

    expect_equal(result$n_observed, 3)

    expect_equal(result$n_missing, 1)

    expect_false(
        result$ordered
    )
})


test_that("Ordered factor ordering is recognised", {

    x = ordered(
        c("High", "Low", "Medium"),
        levels = c("Low", "Medium", "High")
    )

    result = .anon_categorical_extract(
        x,
        "ordinal"
    )

    expect_identical(
        result$labels,
        c("Low", "Medium", "High")
    )

    expect_true(
        result$ordered
    )
})


test_that("Logical categories are correctly counted", {

    result = .anon_categorical_extract(
        c(TRUE, TRUE, FALSE, NA),
        "binary"
    )

    expect_identical(
        result$labels,
        c(FALSE, TRUE)
    )

    expect_equal(
        result$counts,
        c(1, 2)
    )
})


test_that("Character categories are extracted consistently", {

    result = .anon_categorical_extract(
        c("B", "A", "B", NA),
        "nominal"
    )

    expect_identical(
        result$labels,
        c("A", "B")
    )

    expect_equal(
        result$counts,
        c(1, 2)
    )

    expect_null(
        .anon_categorical_extract(
            c("Low", "High"),
            "ordinal"
        )
    )
})


#### 8. Rare Category Protection ####

test_that("Rare categories are suppressed before posterior updating", {

    x = factor(
        rep(
            c("A", "B", "Rare"),
            times = c(50, 30, 2)
        )
    )

    fitted = .anon_fit_categorical(
        x = x,
        variable = "group",
        type = "nominal"
    )

    expect_true(fitted$fitted)

    expect_identical(
        fitted$labels,
        c("A", "B")
    )

    expect_equal(
        fitted$counts,
        c(50, 30)
    )

    expect_equal(
        fitted$posterior,
        c(51, 31)
    )

    expect_equal(
        fitted$n_categories_suppressed,
        1
    )

    expect_equal(
        fitted$n_observations_suppressed,
        2
    )
})


test_that("Suppressed labels are removed from generated factor levels", {

    x = factor(
        rep(
            c("A", "B", "Rare"),
            times = c(50, 30, 2)
        )
    )

    fitted = .anon_fit_categorical(
        x,
        "group",
        "nominal"
    )

    result = .anon_generate_categorical_variable(
        fitted,
        n = 500,
        seed = 123
    )

    expect_true(result$generated)

    expect_false(
        "Rare" %in% as.character(result$values)
    )

    expect_false(
        "Rare" %in% levels(result$values)
    )

    expect_identical(
        levels(result$values),
        c("A", "B")
    )
})


test_that("Suppression thresholds are configurable", {

    x = rep(
        c("A", "B", "C"),
        times = c(20, 10, 4)
    )

    fitted = .anon_fit_categorical(
        x,
        "group",
        "nominal",

        config = .anon_categorical_config(
            min_count = 4
        )
    )

    expect_true(fitted$fitted)

    expect_equal(
        fitted$n_retained,
        3
    )
})


test_that("Complete category suppression prevents generation", {

    fitted = .anon_fit_categorical(
        c("A", "B", "C"),
        "group",
        "nominal"
    )

    expect_false(fitted$fitted)

    expect_identical(
        fitted$status,
        "all_categories_suppressed"
    )
})


#### 9. Categorical Model Estimation ####

test_that("Categorical posterior estimates are correct", {

    x = rep(
        c("A", "B", "C"),
        times = c(50, 30, 20)
    )

    fitted = .anon_fit_categorical(
        x,
        "group",
        "nominal"
    )

    expect_true(fitted$fitted)

    expect_identical(
        fitted$model,
        "dirichlet_categorical"
    )

    expect_equal(
        fitted$posterior,
        c(51, 31, 21)
    )

    expect_equal(
        fitted$posterior_mean,
        c(51, 31, 21) / 103
    )

    expect_equal(
        sum(fitted$posterior_mean),
        1
    )
})


test_that("Binary modelling uses Beta-Bernoulli semantics", {

    x = rep(
        c(FALSE, TRUE),
        times = c(30, 70)
    )

    fitted = .anon_fit_categorical(
        x,
        "employed",
        "binary"
    )

    expect_true(fitted$fitted)

    expect_identical(
        fitted$model,
        "beta_bernoulli"
    )

    expect_equal(
        fitted$posterior,
        c(31, 71)
    )

    expect_equal(
        fitted$posterior_mean[2],
        71 / 102
    )
})


test_that("Constant categories are protected by default", {

    fitted = .anon_fit_categorical(
        rep("A", 100),
        "group",
        "nominal"
    )

    expect_false(fitted$fitted)

    expect_identical(
        fitted$status,
        "single_category_protected"
    )
})


test_that("Identifiers cannot be fitted categorically", {

    fitted = .anon_fit_categorical(
        1:100,
        "id",
        "nominal",
        potential_identifier = TRUE
    )

    expect_false(fitted$fitted)

    expect_identical(
        fitted$status,
        "identifier_excluded"
    )

    expect_null(fitted$labels)
})


test_that("Excessive categorical cardinality is rejected", {

    fitted = .anon_fit_categorical(
        rep(
            LETTERS[1:10],
            each = 10
        ),
        "group",
        "nominal",

        config = .anon_categorical_config(
            max_categories = 5
        )
    )

    expect_false(fitted$fitted)

    expect_identical(
        fitted$status,
        "too_many_categories"
    )
})


#### 10. Categorical Synthetic Generation ####

test_that("Categorical generation preserves eligible labels", {

    fitted = .anon_fit_categorical(
        rep(
            c("A", "B", "C"),
            times = c(50, 30, 20)
        ),
        "group",
        "nominal"
    )

    generated = .anon_generate_categorical_variable(
        fitted,
        n = 500,
        seed = 123
    )

    expect_true(generated$generated)

    expect_length(
        generated$values,
        500
    )

    expect_true(
        all(
            generated$values %in%
                c("A", "B", "C")
        )
    )

    expect_equal(
        sum(generated$probabilities),
        1
    )
})


test_that("Ordinal generation preserves declared factor ordering", {

    x = ordered(
        rep(
            c("Low", "Medium", "High"),
            each = 25
        ),
        levels = c(
            "Low",
            "Medium",
            "High"
        )
    )

    fitted = .anon_fit_categorical(
        x,
        "education",
        "ordinal"
    )

    generated = .anon_generate_categorical_variable(
        fitted,
        n = 100,
        seed = 123
    )

    expect_true(
        is.ordered(generated$values)
    )

    expect_identical(
        levels(generated$values),
        levels(x)
    )

    expect_true(
        generated$class_preserved
    )
})


test_that("Posterior mean generation is supported", {

    fitted = .anon_fit_categorical(
        rep(
            c(FALSE, TRUE),
            times = c(30, 70)
        ),
        "employed",
        "binary"
    )

    result = .anon_categorical_probabilities(
        fitted,
        method = "posterior_mean"
    )

    expect_equal(
        result,
        fitted$posterior_mean
    )
})


test_that("Categorical generation is reproducible", {

    fitted = .anon_fit_categorical(
        rep(c("A", "B", "C"), each = 20),
        "group",
        "nominal"
    )

    first = .anon_generate_categorical_variable(
        fitted,
        n = 100,
        seed = 123
    )

    second = .anon_generate_categorical_variable(
        fitted,
        n = 100,
        seed = 123
    )

    expect_identical(
        first$values,
        second$values
    )

    expect_identical(
        first$probabilities,
        second$probabilities
    )
})


#### 11. Dataset-Level Categorical Generation ####

categorical_test_data = function() {

    data.frame(
        id = 1:100,

        income = rep(
            c(10.5, 20.5, 30.5, 40.5),
            times = 25
        ),

        employed = rep(
            c(TRUE, FALSE),
            times = 50
        ),

        country = factor(
            rep(
                c("Germany", "France", "Spain"),
                length.out = 100
            )
        ),

        education = ordered(
            rep(
                c("Low", "Medium", "High"),
                length.out = 100
            ),
            levels = c(
                "Low",
                "Medium",
                "High"
            )
        )
    )
}


test_that("Categorical-only generation is supported", {

    result = .anon_generate_categorical(
        data = categorical_test_data(),
        n = 50,
        seed = 123
    )

    expect_s3_class(
        result,
        "anonymiser_categorical_generation"
    )

    expect_equal(
        nrow(result$data),
        50
    )

    expect_false(
        "income" %in% names(result$data)
    )

    expect_false(
        "id" %in% names(result$data)
    )

    expect_true(
        "country" %in% names(result$data)
    )

    expect_true(
        "education" %in% names(result$data)
    )

    expect_true(
        "employed" %in% names(result$data)
    )
})


test_that("Selective categorical generation is supported", {

    result = .anon_generate_categorical(
        data = categorical_test_data(),
        variables = "country",
        n = 50,
        seed = 123
    )

    expect_identical(
        names(result$data),
        "country"
    )

    expect_equal(
        nrow(result$data),
        50
    )
})


test_that("Categorical generation does not declare automatic anonymity", {

    result = .anon_generate_categorical(
        data = categorical_test_data(),
        n = 50,
        seed = 123
    )

    expect_true(
        result$privacy$local_only
    )

    expect_false(
        result$privacy$differential_privacy
    )

    expect_false(
        result$privacy$guaranteed_anonymous
    )

    expect_false(
        result$privacy$safe_for_external_release
    )

    expect_false(
        "models" %in% names(result)
    )
})