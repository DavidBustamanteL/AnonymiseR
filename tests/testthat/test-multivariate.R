######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Inverse Marginal Transformations ####

###### 1.1. Continuous Quantile Functions ####

test_that("Continuous quantiles agree with base R", {

    probabilities = c(
        0.1, 0.25, 0.5, 0.75, 0.9
    )

    cases = list(

        normal = list(
            mean = 10,
            sd = 2
        ),

        lognormal = list(
            meanlog = 2,
            sdlog = 0.5
        ),

        exponential = list(
            rate = 2
        ),

        gamma = list(
            shape = 4,
            scale = 2
        ),

        weibull = list(
            shape = 2,
            scale = 5
        ),

        logistic = list(
            location = 10,
            scale = 3
        ),

        beta = list(
            shape1 = 2,
            shape2 = 5
        )
    )

    references = list(
        normal = stats::qnorm(
            probabilities, 10, 2
        ),

        lognormal = stats::qlnorm(
            probabilities, 2, 0.5
        ),

        exponential = stats::qexp(
            probabilities, 2
        ),

        gamma = stats::qgamma(
            probabilities,
            shape = 4,
            scale = 2
        ),

        weibull = stats::qweibull(
            probabilities, 2, 5
        ),

        logistic = stats::qlogis(
            probabilities, 10, 3
        ),

        beta = stats::qbeta(
            probabilities, 2, 5
        )
    )

    for (model in names(cases)) {

        expect_equal(
            .anon_multivariate_quantile(
                probabilities,
                model,
                cases[[model]]
            ),
            references[[model]]
        )
    }
})


###### 1.2. Discrete Quantile Functions ####

test_that("Discrete quantiles agree with base R", {

    probabilities = c(
        0.1, 0.25, 0.5, 0.75, 0.9
    )

    expect_equal(

        .anon_multivariate_quantile(
            probabilities,
            "poisson",
            list(lambda = 5)
        ),

        stats::qpois(
            probabilities,
            lambda = 5
        )
    )

    expect_equal(

        .anon_multivariate_quantile(
            probabilities,
            "negative_binomial",
            list(
                size = 2,
                mu = 5
            )
        ),

        stats::qnbinom(
            probabilities,
            size = 2,
            mu = 5
        )
    )

    expect_equal(

        .anon_multivariate_quantile(
            probabilities,
            "geometric",
            list(prob = 0.4)
        ),

        stats::qgeom(
            probabilities,
            prob = 0.4
        )
    )

    expect_equal(

        .anon_multivariate_quantile(
            probabilities,
            "binomial",
            list(
                size = 10,
                prob = 0.5
            )
        ),

        stats::qbinom(
            probabilities,
            size = 10,
            prob = 0.5
        )
    )

    expect_equal(

        .anon_multivariate_quantile(
            probabilities,
            "bernoulli",
            list(prob = 0.5)
        ),

        stats::qbinom(
            probabilities,
            size = 1,
            prob = 0.5
        )
    )

    expect_equal(

        .anon_multivariate_quantile(
            probabilities,
            "discretised_normal",
            list(
                mean = 10,
                sd = 2
            )
        ),

        floor(
            stats::qnorm(
                probabilities,
                mean = 10,
                sd = 2
            ) + 0.5
        )
    )
})


###### 1.3. Invalid Marginal Transformations ####

test_that("Invalid probabilities and parameters are rejected", {

    expect_null(
        .anon_multivariate_quantile(
            c(0, 0.5, 1),
            "normal",
            list(
                mean = 0,
                sd = 1
            )
        )
    )

    expect_null(
        .anon_multivariate_quantile(
            c(0.1, 0.5, 0.9),
            "normal",
            list(
                mean = 0,
                sd = -1
            )
        )
    )

    expect_null(
        .anon_multivariate_quantile(
            c(0.1, NA, 0.9),
            "normal",
            list(
                mean = 0,
                sd = 1
            )
        )
    )
})


#### 2. Categorical Threshold Transformations ####

test_that("Categorical inverse CDF respects cumulative probabilities", {

    probabilities = c(
        0.1,
        0.2,
        0.3,
        0.6,
        0.9
    )

    result =
        .anon_multivariate_categorical_quantile(
            probabilities,
            c(0.2, 0.4, 0.4)
        )

    expect_equal(
        result,
        c(1, 1, 2, 2, 3)
    )
})


test_that("Invalid category probability vectors are rejected", {

    expect_null(
        .anon_multivariate_categorical_quantile(
            c(0.1, 0.5),
            c(0.2, 0.3)
        )
    )

    expect_null(
        .anon_multivariate_categorical_quantile(
            c(0.1, 0.5),
            c(-0.2, 1.2)
        )
    )

    expect_null(
        .anon_multivariate_categorical_quantile(
            c(0, 1),
            c(0.5, 0.5)
        )
    )
})


#### 3. Multivariate Test Data ####

multivariate_test_data = function(
    n = 1000
) {

    .anon_univariate_with_seed(
        seed = 123,

        fun = function() {

            latent = stats::rnorm(n)

            related = 0.8 * latent +
                sqrt(1 - 0.8^2) *
                stats::rnorm(n)

            data.frame(
                id = seq_len(n),

                income = 50000 +
                    10000 * latent,

                height = 170 +
                    10 * related,

                employed = (
                    latent > 0
                ),

                education = ordered(
                    cut(
                        latent,
                        breaks = c(
                            -Inf,
                            -0.5,
                            0.5,
                            Inf
                        ),
                        labels = c(
                            "Low",
                            "Medium",
                            "High"
                        )
                    ),
                    levels = c(
                        "Low",
                        "Medium",
                        "High"
                    )
                ),

                country = factor(
                    rep(
                        c(
                            "Germany",
                            "France",
                            "Spain"
                        ),
                        length.out = n
                    )
                )
            )
        }
    )
}


#### 4. Numerical Marginal Preparation ####

test_that("Numerical marginal models are correctly prepared", {

    data = multivariate_test_data()

    marginal =
        .anon_multivariate_numeric_marginal(
            x = data$income,
            variable = "income",
            type = "continuous"
        )

    expect_true(
        marginal$fitted
    )

    expect_identical(
        marginal$kind,
        "numerical"
    )

    expect_equal(
        length(marginal$encoding),
        nrow(data)
    )

    expect_true(
        is.list(marginal$model)
    )
})


test_that("Constant marginals are excluded from copula estimation", {

    marginal =
        .anon_multivariate_numeric_marginal(
            x = rep(10, 100),
            variable = "constant",
            type = "continuous"
        )

    expect_false(
        marginal$fitted
    )

    expect_identical(
        marginal$status,
        "constant_excluded_from_copula"
    )
})


#### 5. Categorical Marginal Preparation ####

test_that("Binary marginals are prepared using Bayesian models", {

    data = multivariate_test_data()

    marginal =
        .anon_multivariate_categorical_marginal(
            x = data$employed,
            variable = "employed",
            type = "binary"
        )

    expect_true(
        marginal$fitted
    )

    expect_identical(
        marginal$model$model,
        "beta_bernoulli"
    )

    expect_true(
        all(
            marginal$encoding %in%
                c(1, 2)
        )
    )
})


test_that("Ordinal marginal encoding respects factor order", {

    x = ordered(
        rep(
            c("High", "Low", "Medium"),
            times = 10
        ),
        levels = c(
            "Low",
            "Medium",
            "High"
        )
    )

    marginal =
        .anon_multivariate_categorical_marginal(
            x = x,
            variable = "education",
            type = "ordinal"
        )

    expect_true(
        marginal$fitted
    )

    expect_equal(
        marginal$encoding[1:3],
        c(3, 1, 2)
    )
})


test_that("Rare categories are excluded from latent rank encoding", {

    x = factor(
        rep(
            c("A", "B", "Rare"),
            times = c(50, 30, 2)
        )
    )

    marginal =
        .anon_multivariate_categorical_marginal(
            x = x,
            variable = "group",
            type = "ordinal"
        )

    expect_true(
        marginal$fitted
    )

    expect_equal(
        sum(is.na(marginal$encoding)),
        2
    )

    expect_false(
        "Rare" %in% marginal$model$labels
    )
})


#### 6. Unsupported Marginals ####

test_that("Identifier variables cannot enter the copula", {

    marginal =
        .anon_multivariate_prepare_marginal(
            x = 1:100,
            variable = "id",
            type = "continuous",
            potential_identifier = TRUE
        )

    expect_false(
        marginal$fitted
    )

    expect_identical(
        marginal$status,
        "identifier_excluded"
    )

    expect_null(
        marginal$encoding
    )
})


test_that("Unordered nominal variables are explicitly deferred", {

    marginal =
        .anon_multivariate_prepare_marginal(
            x = factor(
                rep(
                    c("A", "B", "C"),
                    each = 20
                )
            ),
            variable = "country",
            type = "nominal"
        )

    expect_false(
        marginal$fitted
    )

    expect_identical(
        marginal$status,
        "conditional_nominal_generation_deferred"
    )
})


#### 7. Multivariate Synthetic Generation ####

###### 7.1. Result Structure ####

test_that("Multivariate generation returns the expected structure", {

    result = .anon_generate_multivariate(
        data = multivariate_test_data(),
        n = 500,
        seed = 123
    )

    expect_s3_class(
        result,
        "anonymiser_multivariate_generation"
    )

    expect_named(
        result,
        c(
            "status",
            "data",
            "summary",
            "counts",
            "copula",
            "configuration",
            "generation",
            "privacy"
        )
    )

    expect_equal(
        nrow(result$data),
        500
    )

    expect_true(
        result$copula$fitted
    )

    expect_true(
        result$generation$dependence_modelled
    )

    expect_false(
        result$generation$
            dependence_preservation_assessed
    )
})


###### 7.2. Numerical Dependence Recovery ####

test_that("Multivariate generation retains positive numerical dependence", {

    data = multivariate_test_data()

    result = .anon_generate_multivariate(
        data = data,
        variables = c(
            "income",
            "height"
        ),
        n = 5000,
        seed = 123
    )

    original = stats::cor(
        data$income,
        data$height
    )

    synthetic = stats::cor(
        result$data$income,
        result$data$height
    )

    expect_gt(
        synthetic,
        0.6
    )

    expect_lt(
        abs(
            synthetic - original
        ),
        0.1
    )
})


###### 7.3. Negative Numerical Dependence ####

test_that("Negative numerical dependence is retained", {

    data = multivariate_test_data()

    data$height = -data$height

    result = .anon_generate_multivariate(
        data = data,
        variables = c(
            "income",
            "height"
        ),
        n = 3000,
        seed = 123
    )

    expect_lt(
        stats::cor(
            result$data$income,
            result$data$height
        ),
        -0.6
    )
})


###### 7.4. Binary Dependence ####

test_that("Binary and numerical variables retain dependence direction", {

    result = .anon_generate_multivariate(
        data = multivariate_test_data(),

        variables = c(
            "income",
            "employed"
        ),

        n = 3000,

        seed = 123
    )

    expect_true(
        is.logical(
            result$data$employed
        )
    )

    expect_gt(
        stats::cor(
            result$data$income,
            as.numeric(
                result$data$employed
            )
        ),
        0.3
    )
})


###### 7.5. Ordinal Dependence ####

test_that("Ordinal dependence and factor ordering are retained", {

    data = multivariate_test_data()

    result = .anon_generate_multivariate(
        data = data,

        variables = c(
            "income",
            "education"
        ),

        n = 3000,

        seed = 123
    )

    expect_true(
        is.ordered(
            result$data$education
        )
    )

    expect_identical(
        levels(result$data$education),
        levels(data$education)
    )

    expect_gt(
        stats::cor(
            result$data$income,
            as.numeric(
                result$data$education
            ),
            method = "spearman"
        ),
        0.3
    )
})


###### 7.6. Selective Multivariate Generation ####

test_that("Selective multivariate generation is supported", {

    result = .anon_generate_multivariate(
        data = multivariate_test_data(),

        variables = c(
            "height",
            "income"
        ),

        n = 100,

        seed = 123
    )

    expect_identical(
        names(result$data),
        c(
            "income",
            "height"
        )
    )

    expect_equal(
        dim(result$data),
        c(100, 2)
    )

    expect_identical(
        result$status,
        "generated"
    )
})


###### 7.7. Identifier Protection ####

test_that("Identifiers remain excluded from joint generation", {

    result = .anon_generate_multivariate(
        data = multivariate_test_data(),
        n = 100,
        seed = 123
    )

    expect_false(
        "id" %in% names(result$data)
    )

    expect_false(
        "id" %in%
            result$copula$variables
    )
})


test_that("Manual typing does not bypass copula identifier protection", {

    result = .anon_generate_multivariate(
        data = multivariate_test_data(),

        variables = c(
            "id",
            "income"
        ),

        types = list(
            id = "continuous"
        ),

        n = 100,

        seed = 123
    )

    expect_false(
        "id" %in% names(result$data)
    )

    expect_false(
        "id" %in%
            result$copula$variables
    )
})


###### 7.8. Single Variable Generation ####

test_that("Single-variable copulas do not claim multivariate dependence", {

    result = .anon_generate_multivariate(
        data = multivariate_test_data(),
        variables = "income",
        n = 100,
        seed = 123
    )

    expect_equal(
        dim(result$data),
        c(100, 1)
    )

    expect_false(
        result$generation$dependence_modelled
    )

    expect_equal(
        dim(result$copula$correlation),
        c(1, 1)
    )
})


###### 7.9. Missing Observations ####

test_that("Copula generation handles incomplete numerical data", {

    data = multivariate_test_data()

    data$income[1:50] = NA

    data$height[51:100] = NA

    result = .anon_generate_multivariate(
        data = data,
        variables = c(
            "income",
            "height"
        ),
        n = 100,
        seed = 123
    )

    expect_true(
        result$copula$fitted
    )

    expect_equal(
        result$copula$sample_sizes[
            "income",
            "height"
        ],
        900
    )

    expect_false(
        anyNA(result$data)
    )

    expect_false(
        result$generation$missingness_generated
    )
})


###### 7.10. Reproducibility ####

test_that("Multivariate synthetic datasets are reproducible", {

    data = multivariate_test_data()

    first = .anon_generate_multivariate(
        data,
        n = 100,
        seed = 123
    )

    second = .anon_generate_multivariate(
        data,
        n = 100,
        seed = 123
    )

    expect_identical(
        first$data,
        second$data
    )

    expect_identical(
        first$summary,
        second$summary
    )
})


###### 7.11. Strict Failure Handling ####

test_that("Strict multivariate generation reports excluded variables", {

    expect_error(

        .anon_generate_multivariate(
            data = multivariate_test_data(),
            variables = "id",
            n = 100,

            config = .anon_copula_config(
                on_failure = "error"
            )
        ),

        "Synthetic generation failed"
    )
})


###### 7.12. Privacy Safeguards ####

test_that("Multivariate results retain privacy safeguards", {

    data = multivariate_test_data()

    original = data

    result = .anon_generate_multivariate(
        data,
        n = 100,
        seed = 123
    )

    expect_identical(
        data,
        original
    )

    expect_true(
        result$privacy$local_only
    )

    expect_false(
        result$privacy$original_columns_copied
    )

    expect_false(
        result$privacy$raw_observations_retained
    )

    expect_false(
        result$privacy$latent_observations_retained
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


#### 8. Complete Multivariate Generation ####

###### 8.1. Complete Multivariate Test Data ####

complete_multivariate_test_data = function() {

    data = multivariate_test_data(
        n = 1000
    )

    shares = .anon_dirichlet_draw(
        n = 1000,
        alpha = c(4, 3, 2, 1),
        seed = 456
    )

    shares = as.data.frame(shares)

    names(shares) = c(
        "housing",
        "food",
        "transport",
        "other"
    )

    cbind(
        data,
        shares
    )
}


###### 8.2. Complete Generation Structure ####

test_that("The complete engine generates all supported variable types", {

    data = complete_multivariate_test_data()

    result =
        .anon_generate_multivariate_complete(
            data = data,
            n = 500,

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
        "anonymiser_complete_generation"
    )

    expect_equal(
        nrow(result$data),
        500
    )

    expect_true(
        "income" %in% names(result$data)
    )

    expect_true(
        "employed" %in% names(result$data)
    )

    expect_true(
        "education" %in% names(result$data)
    )

    expect_true(
        "country" %in% names(result$data)
    )

    expect_false(
        "id" %in% names(result$data)
    )

    expect_true(
        is.factor(result$data$country)
    )

    expect_true(
        is.ordered(result$data$education)
    )
})


###### 8.3. Preservation of Composition Totals ####

test_that("Complete multivariate generation preserves composition totals", {

    data = complete_multivariate_test_data()

    variables = c(
        "housing",
        "food",
        "transport",
        "other"
    )

    result =
        .anon_generate_multivariate_complete(
            data = data,
            n = 100,

            compositions = list(
                expenditure = variables
            ),

            seed = 123
        )

    expect_equal(

        unname(
            rowSums(
                result$data[
                    ,
                    variables
                ]
            )
        ),

        rep(1, 100),

        tolerance = 1e-12
    )

    expect_true(
        result$generation$
            compositional_constraints_enforced
    )
})


###### 8.4. Dependence Utility Integration ####

test_that("Complete generation includes dependence utility diagnostics", {

    result =
        .anon_generate_multivariate_complete(
            data = complete_multivariate_test_data(),

            variables = c(
                "income",
                "height",
                "employed",
                "education"
            ),

            n = 500,

            seed = 123
        )

    expect_s3_class(
        result$dependence_utility,
        "anonymiser_dependence_utility"
    )

    expect_true(
        result$generation$
            dependence_preservation_assessed
    )

    expect_gt(
        nrow(
            result$dependence_utility$comparison
        ),
        0
    )

    expect_true(
        is.finite(
            result$dependence_utility$
                summary$primary_mae
        )
    )
})


###### 8.5. Optional Dependence Utility Assessment ####

test_that("Dependence utility assessment can be disabled", {

    result =
        .anon_generate_multivariate_complete(
            data = complete_multivariate_test_data(),

            variables = c(
                "income",
                "height"
            ),

            n = 100,

            seed = 123,

            assess_dependence = FALSE
        )

    expect_null(
        result$dependence_utility
    )

    expect_false(
        result$generation$
            dependence_preservation_assessed
    )
})


###### 8.6. Nominal-Only Generation ####

test_that("Nominal-only datasets remain supported", {

    data = data.frame(

        group = factor(
            rep(
                c("Low", "Medium", "High"),
                each = 100
            )
        ),

        country = factor(
            rep(
                c("A", "B", "C"),
                each = 100
            )
        )
    )

    result =
        .anon_generate_multivariate_complete(
            data = data,
            n = 500,
            seed = 123
        )

    expect_equal(
        dim(result$data),
        c(500, 2)
    )

    expect_false(
        result$generation$dependence_modelled
    )

    expect_true(
        result$generation$
            nominal_conditioning_used
    )

    expect_true(
        result$generation$
            dependence_preservation_assessed
    )
})


###### 8.7. Reproducibility ####

test_that("Complete multivariate generation is reproducible", {

    data = complete_multivariate_test_data()

    variables = c(
        "income",
        "height",
        "country"
    )

    first =
        .anon_generate_multivariate_complete(
            data = data,
            variables = variables,
            n = 100,
            seed = 123
        )

    second =
        .anon_generate_multivariate_complete(
            data = data,
            variables = variables,
            n = 100,
            seed = 123
        )

    expect_identical(
        first$data,
        second$data
    )
})


###### 8.8. Partial Composition Selection ####

test_that("Complete generation rejects partially selected compositions", {

    expect_error(

        .anon_generate_multivariate_complete(
            data = complete_multivariate_test_data(),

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

            n = 100,

            seed = 123
        ),

        "must be selected together"
    )
})


###### 8.9. Privacy Safeguards ####

test_that("Complete generation remains subject to disclosure assessment", {

    result =
        .anon_generate_multivariate_complete(
            data = complete_multivariate_test_data(),

            variables = c(
                "income",
                "height",
                "country"
            ),

            n = 100,

            seed = 123
        )

    expect_true(
        result$privacy$local_only
    )

    expect_false(
        result$privacy$original_columns_copied
    )

    expect_false(
        result$privacy$raw_observations_retained
    )

    expect_false(
        result$privacy$guaranteed_anonymous
    )

    expect_false(
        result$privacy$disclosure_risk_assessed
    )

    expect_false(
        result$privacy$safe_for_external_release
    )
})