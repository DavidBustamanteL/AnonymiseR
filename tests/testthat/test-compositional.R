######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Compositional Configuration ####

test_that("Default compositional configuration is valid", {

    config = .anon_compositional_config()

    expect_equal(config$min_complete, 10)

    expect_equal(config$maxit, 500)

    expect_equal(config$tolerance, 1e-8)

    expect_equal(config$sum_tolerance, 1e-6)

    expect_identical(config$on_failure, "omit")
})


test_that("Invalid compositional configurations are rejected", {

    expect_error(
        .anon_compositional_config(min_complete = 1)
    )

    expect_error(
        .anon_compositional_config(maxit = 0)
    )

    expect_error(
        .anon_compositional_config(tolerance = -1)
    )

    expect_error(
        .anon_compositional_config(sum_tolerance = 0)
    )

    expect_error(
        .anon_compositional_config(on_failure = "invalid")
    )
})


#### 2. Compositional Test Data ####

compositional_test_data = function(
    n = 500,
    total = 1
) {

    shares = .anon_dirichlet_draw(
        n = n,
        alpha = c(4, 3, 2, 1),
        seed = 123
    )

    result = as.data.frame(
        shares * total
    )

    names(result) = c(
        "housing",
        "food",
        "transport",
        "other"
    )

    result
}


#### 3. Composition Group Validation ####

test_that("Valid composition groups are accepted", {

    groups = list(
        expenditure = c(
            "housing",
            "food",
            "transport",
            "other"
        )
    )

    data = compositional_test_data()

    expect_identical(
        .anon_compositional_validate_groups(
            groups,
            names(data)
        ),
        groups
    )
})


test_that("Invalid composition groups are rejected", {

    variables = c(
        "A", "B", "C", "D"
    )

    expect_error(
        .anon_compositional_validate_groups(
            c("A", "B"),
            variables
        )
    )

    expect_error(
        .anon_compositional_validate_groups(
            list(c("A", "B")),
            variables
        )
    )

    expect_error(
        .anon_compositional_validate_groups(
            list(group = "A"),
            variables
        )
    )

    expect_error(
        .anon_compositional_validate_groups(
            list(group = c("A", "unknown")),
            variables
        )
    )

    expect_error(
        .anon_compositional_validate_groups(
            list(group = c("A", "A")),
            variables
        )
    )

    expect_error(
        .anon_compositional_validate_groups(
            list(
                first = c("A", "B"),
                second = c("B", "C")
            ),
            variables
        )
    )
})


test_that("Composition totals can be specified by group", {

    expect_equal(
        .anon_compositional_totals(
            totals = 100,
            groups = c("first", "second")
        ),
        c(first = 100, second = 100)
    )

    expect_equal(
        .anon_compositional_totals(
            totals = c(first = 1, second = 100),
            groups = c("first", "second")
        ),
        c(first = 1, second = 100)
    )

    expect_error(
        .anon_compositional_totals(
            totals = c(first = 1),
            groups = c("first", "second")
        )
    )

    expect_error(
        .anon_compositional_totals(
            totals = 0,
            groups = "first"
        )
    )
})


#### 4. Compositional Data Preparation ####

test_that("Valid share data are correctly prepared", {

    data = compositional_test_data()

    result = .anon_compositional_prepare(
        as.matrix(data),
        total = 1
    )

    expect_identical(
        result$status,
        "prepared"
    )

    expect_equal(
        result$n_used,
        nrow(data)
    )

    expect_equal(
        result$n_incomplete,
        0
    )

    expect_equal(
        rowSums(result$values),
        rep(1, nrow(data)),
        tolerance = 1e-12
    )
})


test_that("Percentage shares are converted to unit proportions", {

    data = compositional_test_data(
        total = 100
    )

    result = .anon_compositional_prepare(
        as.matrix(data),
        total = 100
    )

    expect_identical(
        result$status,
        "prepared"
    )

    expect_equal(
        rowSums(result$values),
        rep(1, nrow(data)),
        tolerance = 1e-12
    )

    expect_true(
        all(result$values < 1)
    )
})


test_that("Incomplete compositions are excluded rowwise", {

    data = compositional_test_data(
        n = 100
    )

    data$housing[1:5] = NA

    data$food[6:10] = Inf

    result = .anon_compositional_prepare(
        as.matrix(data)
    )

    expect_equal(result$n_total, 100)

    expect_equal(result$n_used, 90)

    expect_equal(result$n_incomplete, 10)
})


test_that("Invalid composition totals are rejected", {

    data = compositional_test_data()

    data$housing[1] =
        data$housing[1] + 0.1

    result = .anon_compositional_prepare(
        as.matrix(data)
    )

    expect_identical(
        result$status,
        "invalid_composition_total"
    )

    expect_null(result$values)
})


test_that("Negative compositional shares are rejected", {

    data = compositional_test_data()

    data$housing[1] = -0.1

    result = .anon_compositional_prepare(
        as.matrix(data)
    )

    expect_identical(
        result$status,
        "invalid_composition_support"
    )
})


test_that("Boundary shares are not silently replaced", {

    data = compositional_test_data()

    data[1, ] = c(
        0,
        0.4,
        0.4,
        0.2
    )

    result = .anon_compositional_prepare(
        as.matrix(data)
    )

    expect_identical(
        result$status,
        "boundary_not_supported"
    )

    expect_null(result$values)
})


test_that("Constant compositions are explicitly detected", {

    x = matrix(
        rep(
            c(0.4, 0.3, 0.2, 0.1),
            times = 20
        ),
        nrow = 20,
        byrow = TRUE
    )

    result = .anon_compositional_prepare(x)

    expect_identical(
        result$status,
        "constant_composition"
    )
})


#### 5. Dirichlet Maximum Likelihood ####

test_that("Dirichlet log-likelihood matches its analytical formula", {

    alpha = c(2, 3, 4)

    x = matrix(
        c(
            0.2, 0.3, 0.5,
            0.3, 0.3, 0.4
        ),
        nrow = 2,
        byrow = TRUE
    )

    reference = sum(

        apply(
            x,
            1L,

            function(row) {

                lgamma(sum(alpha)) -
                    sum(lgamma(alpha)) +
                    sum(
                        (alpha - 1) * log(row)
                    )
            }
        )
    )

    result = .anon_compositional_loglik(
        alpha = alpha,
        n = nrow(x),
        sum_log = colSums(log(x))
    )

    expect_equal(
        result,
        reference
    )
})


test_that("Dirichlet analytical score agrees with numerical derivatives", {

    alpha = c(2, 3, 4)

    x = matrix(
        c(
            0.2, 0.3, 0.5,
            0.3, 0.3, 0.4
        ),
        nrow = 2,
        byrow = TRUE
    )

    sum_log = colSums(log(x))

    score = .anon_compositional_score(
        alpha,
        nrow(x),
        sum_log
    )

    numerical = numeric(
        length(alpha)
    )

    h = 1e-5

    for (j in seq_along(alpha)) {

        upper = lower = alpha

        upper[j] = upper[j] + h

        lower[j] = lower[j] - h

        numerical[j] = (
            .anon_compositional_loglik(
                upper,
                nrow(x),
                sum_log
            ) -
                .anon_compositional_loglik(
                    lower,
                    nrow(x),
                    sum_log
                )
        ) / (2 * h)
    }

    expect_equal(
        score,
        numerical,
        tolerance = 1e-6
    )
})


test_that("Dirichlet concentration parameters can be recovered", {

    alpha = c(4, 3, 2, 1)

    x = .anon_dirichlet_draw(
        n = 5000,
        alpha = alpha,
        seed = 123
    )

    fitted = .anon_compositional_estimate(x)

    expect_identical(
        fitted$status,
        "fitted"
    )

    expect_equal(
        fitted$convergence,
        0
    )

    expect_true(
        all(fitted$alpha > 0)
    )

    expect_true(
        all(
            abs(fitted$alpha - alpha) < 0.4
        )
    )

    expect_true(
        is.finite(fitted$loglik)
    )
})


#### 6. Composition Model Fitting ####

test_that("A complete composition can be fitted", {

    data = compositional_test_data()

    fitted = .anon_fit_composition(
        data = data,
        variables = names(data),
        group = "expenditure"
    )

    expect_true(fitted$fitted)

    expect_identical(
        fitted$model,
        "dirichlet"
    )

    expect_equal(
        length(fitted$alpha),
        4
    )

    expect_equal(
        sum(fitted$expected_shares),
        1
    )

    expect_equal(
        dim(fitted$covariance),
        c(4, 4)
    )

    expect_true(
        isSymmetric(fitted$covariance)
    )
})


test_that("Composition fitting protects potential identifiers", {

    data = compositional_test_data()

    data$id = seq_len(nrow(data))

    fitted = .anon_fit_composition(
        data = data,
        variables = c(
            "id",
            "housing"
        )
    )

    expect_false(fitted$fitted)

    expect_identical(
        fitted$status,
        "identifier_excluded"
    )
})


test_that("Non-numerical composition variables are rejected", {

    data = compositional_test_data()

    data$housing = factor(
        rep(
            c("A", "B"),
            length.out = nrow(data)
        )
    )

    fitted = .anon_fit_composition(
        data = data,
        variables = names(data)
    )

    expect_false(fitted$fitted)

    expect_identical(
        fitted$status,
        "non_numeric_composition"
    )
})


#### 7. Joint Composition Generation ####

test_that("Synthetic shares sum to one", {

    data = compositional_test_data()

    fitted = .anon_fit_composition(
        data,
        variables = names(data)
    )

    generated = .anon_generate_composition(
        fitted,
        n = 1000,
        seed = 123
    )

    expect_true(generated$generated)

    expect_equal(
        dim(generated$data),
        c(1000, 4)
    )

    expect_equal(
        rowSums(generated$data),
        rep(1, 1000),
        tolerance = 1e-12
    )

    expect_true(
        all(as.matrix(generated$data) > 0)
    )

    expect_true(
        all(as.matrix(generated$data) < 1)
    )

    expect_identical(
        names(generated$data),
        names(data)
    )
})


test_that("Percentage compositions sum to 100", {

    data = compositional_test_data(
        total = 100
    )

    fitted = .anon_fit_composition(
        data,
        variables = names(data),
        total = 100
    )

    generated = .anon_generate_composition(
        fitted,
        n = 500,
        seed = 123
    )

    expect_true(generated$generated)

    expect_equal(
        rowSums(generated$data),
        rep(100, 500),
        tolerance = 1e-10
    )

    expect_equal(
        sum(fitted$expected_shares),
        100
    )
})


test_that("Composition generation is reproducible", {

    data = compositional_test_data()

    fitted = .anon_fit_composition(
        data,
        variables = names(data)
    )

    first = .anon_generate_composition(
        fitted,
        n = 100,
        seed = 123
    )

    second = .anon_generate_composition(
        fitted,
        n = 100,
        seed = 123
    )

    expect_identical(
        first$data,
        second$data
    )
})


test_that("Unsuccessful composition models cannot generate data", {

    data = compositional_test_data()

    data[1, ] = c(
        0,
        0.4,
        0.4,
        0.2
    )

    fitted = .anon_fit_composition(
        data,
        variables = names(data)
    )

    result = .anon_generate_composition(
        fitted,
        n = 100,
        seed = 123
    )

    expect_false(result$generated)

    expect_identical(
        result$status,
        "boundary_not_supported"
    )

    expect_null(result$data)
})


#### 8. Dataset-Level Compositional Generation ####

test_that("Named composition groups generate jointly", {

    data = compositional_test_data()

    result = .anon_generate_compositional(
        data = data,

        compositions = list(
            expenditure = names(data)
        ),

        n = 100,

        seed = 123
    )

    expect_s3_class(
        result,
        "anonymiser_compositional_generation"
    )

    expect_equal(
        nrow(result$data),
        100
    )

    expect_equal(
        result$counts$n_groups_generated,
        1
    )

    expect_equal(
        rowSums(result$data),
        rep(1, 100),
        tolerance = 1e-12
    )
})


test_that("Multiple composition groups can use different totals", {

    first = compositional_test_data(
        n = 100,
        total = 1
    )

    second = compositional_test_data(
        n = 100,
        total = 100
    )

    names(second) = paste0(
        "percentage_",
        names(second)
    )

    data = cbind(
        first,
        second
    )

    result = .anon_generate_compositional(
        data = data,

        compositions = list(
            shares = names(first),
            percentages = names(second)
        ),

        totals = c(
            shares = 1,
            percentages = 100
        ),

        n = 50,

        seed = 123
    )

    expect_equal(
        result$counts$n_groups_generated,
        2
    )

    expect_equal(
        rowSums(
            result$data[names(first)]
        ),
        rep(1, 50)
    )

    expect_equal(
        rowSums(
            result$data[names(second)]
        ),
        rep(100, 50)
    )
})


#### 9. Unified Independent Generation ####

independent_test_data = function() {

    shares = compositional_test_data(
        n = 100
    )

    data = data.frame(
        id = 1:100,

        income = rep(
            c(10.5, 20.5, 30.5, 40.5),
            times = 25
        ),

        country = factor(
            rep(
                c("Germany", "France", "Spain"),
                length.out = 100
            )
        ),

        employed = rep(
            c(TRUE, FALSE),
            times = 50
        )
    )

    cbind(
        data,
        shares
    )
}


test_that("Numerical categorical and compositional generation work together", {

    data = independent_test_data()

    result = .anon_generate_independent(
        data = data,
        n = 50,

        compositions = list(
            expenditure = c(
                "housing",
                "food",
                "transport",
                "other"
            )
        ),

        seed = 123
    )

    expect_s3_class(
        result,
        "anonymiser_independent_generation"
    )

    expect_equal(
        nrow(result$data),
        50
    )

    expect_true(
        "income" %in% names(result$data)
    )

    expect_true(
        "country" %in% names(result$data)
    )

    expect_true(
        "employed" %in% names(result$data)
    )

    expect_false(
        "id" %in% names(result$data)
    )

    expect_equal(

        unname(
            rowSums(
                result$data[
                    ,
                    c(
                        "housing",
                        "food",
                        "transport",
                        "other"
                    )
                ]
            )
        ),

        rep(1, 50),

        tolerance = 1e-12
    )

    expect_true(
        result$generation$
            compositional_constraints_enforced
    )

    expect_false(
        result$generation$dependence_preserved
    )
})


test_that("Partially selected composition groups are rejected", {

    data = independent_test_data()

    expect_error(

        .anon_generate_independent(
            data = data,
            variables = c(
                "income",
                "housing"
            ),

            compositions = list(
                expenditure = c(
                    "housing",
                    "food",
                    "transport",
                    "other"
                )
            ),

            n = 50,
            seed = 123
        ),

        "must be selected together"
    )
})


test_that("Unified generation preserves original column ordering", {

    data = independent_test_data()

    result = .anon_generate_independent(
        data = data,

        variables = c(
            "country",
            "income",
            "employed"
        ),

        n = 50,

        seed = 123
    )

    expect_identical(
        names(result$data),
        c(
            "income",
            "country",
            "employed"
        )
    )
})


test_that("Unified generation is reproducible", {

    data = independent_test_data()

    first = .anon_generate_independent(
        data = data,
        variables = c(
            "income",
            "country"
        ),
        n = 50,
        seed = 123
    )

    second = .anon_generate_independent(
        data = data,
        variables = c(
            "income",
            "country"
        ),
        n = 50,
        seed = 123
    )

    expect_identical(
        first$data,
        second$data
    )
})


#### 10. Privacy Safeguards ####

test_that("Composition generation does not modify original data", {

    data = compositional_test_data()

    original = data

    result = .anon_generate_compositional(
        data = data,

        compositions = list(
            expenditure = names(data)
        ),

        n = 50,

        seed = 123
    )

    expect_identical(
        data,
        original
    )
})


test_that("Composition generation is not declared automatically anonymous", {

    data = compositional_test_data()

    result = .anon_generate_compositional(
        data,

        compositions = list(
            expenditure = names(data)
        ),

        n = 50,

        seed = 123
    )

    expect_true(
        result$privacy$local_only
    )

    expect_false(
        result$privacy$empirical_resampling_used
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
})