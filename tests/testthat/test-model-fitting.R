######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Model Fitting Configuration ####

test_that("Default model fitting configuration is valid", {

    config = .anon_fitting_config()

    expect_identical(
        config$criterion,
        "AIC"
    )

    expect_equal(
        config$min_complete,
        5L
    )

    expect_equal(
        config$maxit,
        500L
    )

    expect_equal(
        config$tolerance,
        1e-8
    )
})


test_that("Custom model fitting configuration is supported", {

    config = .anon_fitting_config(
        criterion = "BIC",
        min_complete = 10L,
        maxit = 100L,
        tolerance = 1e-6
    )

    expect_identical(
        config$criterion,
        "BIC"
    )

    expect_equal(
        config$min_complete,
        10L
    )

    expect_equal(
        config$maxit,
        100L
    )

    expect_equal(
        config$tolerance,
        1e-6
    )
})


test_that("Invalid model fitting configurations are rejected", {

    expect_error(
        .anon_fitting_config(
            criterion = "invalid"
        )
    )

    expect_error(
        .anon_fitting_config(
            min_complete = 1
        )
    )

    expect_error(
        .anon_fitting_config(
            min_complete = 2.5
        )
    )

    expect_error(
        .anon_fitting_config(
            maxit = 0
        )
    )

    expect_error(
        .anon_fitting_config(
            tolerance = -1
        )
    )

    expect_error(
        .anon_fitting_config(
            tolerance = Inf
        )
    )
})


#### 2. Supported Models ####

test_that("Expected distribution models are available", {

    models = .anon_fitting_supported_models()

    expect_length(
        models,
        14
    )

    expect_equal(
        length(unique(models)),
        length(models)
    )

    expect_true(
        "normal" %in% models
    )

    expect_true(
        "negative_binomial" %in% models
    )

    expect_true(
        "discretised_normal" %in% models
    )

    expect_true(
        "constant" %in% models
    )
})


test_that("Model scales are correctly classified", {

    for (
        model in .anon_fitting_continuous_models()
    ) {

        expect_identical(
            .anon_fitting_model_scale(model),
            "continuous"
        )
    }

    for (
        model in .anon_fitting_discrete_models()
    ) {

        expect_identical(
            .anon_fitting_model_scale(model),
            "discrete"
        )
    }

    expect_identical(
        .anon_fitting_model_scale("constant"),
        "degenerate"
    )
})


#### 3. Data Preparation ####

test_that("Non-finite observations are excluded", {

    x = c(
        1, 2, NA, Inf, -Inf, NaN, 3
    )

    expect_equal(
        .anon_fitting_finite(x),
        c(1, 2, 3)
    )
})


test_that("Integer support is correctly evaluated", {

    expect_true(
        .anon_fitting_is_integer(
            1:10
        )
    )

    expect_true(
        .anon_fitting_is_integer(
            -5:5
        )
    )

    expect_false(
        .anon_fitting_is_integer(
            c(1, 2, 2.5)
        )
    )

    expect_false(
        .anon_fitting_is_integer(
            c(1, NA)
        )
    )

    expect_false(
        .anon_fitting_is_integer(
            c(1, Inf)
        )
    )

    expect_false(
        .anon_fitting_is_integer(
            numeric(0)
        )
    )
})


test_that("MLE standard deviation is correctly computed", {

    x = c(2, 4, 6, 8, 10)

    expected = sqrt(
        mean(
            (x - mean(x))^2
        )
    )

    expect_equal(
        .anon_fitting_sd_mle(x),
        expected
    )

    expect_equal(
        .anon_fitting_sd_mle(
            rep(0, 10)
        ),
        0
    )

    expect_true(
        is.na(
            .anon_fitting_sd_mle(1)
        )
    )
})


#### 4. Candidate Model Selection ####

test_that("Candidate models respect measurement scales", {

    continuous =
        .anon_fitting_candidates(
            "continuous"
        )

    expect_true(
        all(
            continuous %in%
                .anon_fitting_continuous_models()
        )
    )

    count =
        .anon_fitting_candidates(
            "count"
        )

    expect_true(
        all(
            count %in%
                .anon_fitting_discrete_models()
        )
    )

    expect_identical(
        .anon_fitting_candidates("binary"),
        "bernoulli"
    )

    expect_identical(
        .anon_fitting_candidates("proportion"),
        "beta"
    )

    expect_identical(
        .anon_fitting_candidates("date"),
        "discretised_normal"
    )

    expect_length(
        .anon_fitting_candidates("identifier"),
        0
    )

    expect_length(
        .anon_fitting_candidates("nominal"),
        0
    )

    expect_length(
        .anon_fitting_candidates("ordinal"),
        0
    )
})


test_that("Binomial models require known trials", {

    expect_false(
        "binomial" %in%
            .anon_fitting_candidates("count")
    )

    expect_true(
        "binomial" %in%
            .anon_fitting_candidates(
                "count",
                trials = 10
            )
    )

    expect_error(
        .anon_fitting_validate_trials(0)
    )

    expect_error(
        .anon_fitting_validate_trials(2.5)
    )

    expect_error(
        .anon_fitting_validate_trials(Inf)
    )
})


#### 5. Distribution Support ####

test_that("Distribution support restrictions are respected", {

    expect_true(
        .anon_fitting_model_support(
            c(-10, 0, 10),
            "normal"
        )
    )

    expect_false(
        .anon_fitting_model_support(
            c(-1, 0, 1),
            "lognormal"
        )
    )

    expect_false(
        .anon_fitting_model_support(
            c(0, 1, 2),
            "gamma"
        )
    )

    expect_false(
        .anon_fitting_model_support(
            c(0, 1, 2),
            "weibull"
        )
    )

    expect_true(
        .anon_fitting_model_support(
            c(0, 1, 2),
            "exponential"
        )
    )

    expect_false(
        .anon_fitting_model_support(
            c(0, 0.5, 1),
            "beta"
        )
    )

    expect_true(
        .anon_fitting_model_support(
            c(0.1, 0.5, 0.9),
            "beta"
        )
    )

    expect_false(
        .anon_fitting_model_support(
            c(1, 2.5, 3),
            "poisson"
        )
    )

    expect_false(
        .anon_fitting_model_support(
            c(-1, 0, 1),
            "negative_binomial"
        )
    )

    expect_false(
        .anon_fitting_model_support(
            1:10,
            "binomial",
            trials = 5
        )
    )

    expect_true(
        .anon_fitting_model_support(
            0:5,
            "binomial",
            trials = 5
        )
    )

    expect_false(
        .anon_fitting_model_support(
            1:5,
            "binomial"
        )
    )

    expect_true(
        .anon_fitting_model_support(
            -5:5,
            "discretised_normal"
        )
    )
})


#### 6. Discretised Normal Distribution ####

test_that("Discretised normal probabilities agree with CDF differences", {

    x = -5:5

    expected =
        stats::pnorm(x + 0.5) -
        stats::pnorm(x - 0.5)

    result = exp(
        .anon_fitting_d_discretised_normal(
            x = x,
            mean = 0,
            sd = 1
        )
    )

    expect_equal(
        result,
        expected,
        tolerance = 1e-10
    )

    expect_equal(
        sum(
            exp(
                .anon_fitting_d_discretised_normal(
                    -100:100,
                    mean = 0,
                    sd = 1
                )
            )
        ),
        1
    )
})


test_that("Discretised normal probabilities are stable in the tails", {

    result =
        .anon_fitting_d_discretised_normal(
            c(-40, 40),
            mean = 0,
            sd = 1
        )

    expect_true(
        all(is.finite(result))
    )

    expect_equal(
        result[1],
        result[2]
    )
})


test_that("Discretised normal cumulative probabilities are correct", {

    q = -5:5

    expect_equal(
        .anon_fitting_p_discretised_normal(
            q,
            mean = 0,
            sd = 1
        ),
        stats::pnorm(q + 0.5)
    )
})


#### 7. Information Criteria ####

test_that("Information criteria are correctly calculated", {

    loglik = -100

    k = 2

    n = 50

    expect_equal(
        .anon_fitting_aic(
            loglik,
            k
        ),
        204
    )

    expect_equal(
        .anon_fitting_bic(
            loglik,
            k,
            n
        ),
        200 + 2 * log(50)
    )
})


test_that("Estimated parameter counts are correct", {

    expect_equal(
        .anon_fitting_parameter_count("normal"),
        2
    )

    expect_equal(
        .anon_fitting_parameter_count("poisson"),
        1
    )

    expect_equal(
        .anon_fitting_parameter_count("binomial"),
        1
    )

    expect_equal(
        .anon_fitting_parameter_count(
            "negative_binomial"
        ),
        2
    )

    expect_equal(
        .anon_fitting_parameter_count("constant"),
        0
    )
})


#### 8. Closed-Form Distribution Fitting ####

###### 8.1. Normal Distribution ####

test_that("Normal MLE agrees with its analytical solution", {

    x = c(
        10, 15, 20, 25, 30, 35
    )

    fit = .anon_fit_model(
        x = x,
        model = "normal"
    )

    expect_true(fit$fitted)

    expect_identical(
        fit$status,
        "fitted"
    )

    expect_equal(
        fit$parameters$mean,
        mean(x)
    )

    expect_equal(
        fit$parameters$sd,
        sqrt(
            mean(
                (x - mean(x))^2
            )
        )
    )

    expect_equal(
        fit$loglik,
        sum(
            stats::dnorm(
                x,
                mean = fit$parameters$mean,
                sd = fit$parameters$sd,
                log = TRUE
            )
        )
    )

    expect_equal(
        fit$aic,
        -2 * fit$loglik + 4
    )

    expect_equal(
        fit$bic,
        -2 * fit$loglik +
            2 * log(length(x))
    )
})


###### 8.2. Log-Normal Distribution ####

test_that("Log-normal MLE agrees with its analytical solution", {

    x = c(
        1, 2, 3, 5, 10, 20
    )

    fit = .anon_fit_model(
        x,
        "lognormal"
    )

    expect_true(fit$fitted)

    expect_equal(
        fit$parameters$meanlog,
        mean(log(x))
    )

    expect_equal(
        fit$parameters$sdlog,
        sqrt(
            mean(
                (log(x) - mean(log(x)))^2
            )
        )
    )

    expect_equal(
        fit$loglik,
        sum(
            stats::dlnorm(
                x,
                fit$parameters$meanlog,
                fit$parameters$sdlog,
                log = TRUE
            )
        )
    )
})


###### 8.3. Exponential Distribution ####

test_that("Exponential MLE agrees with its analytical solution", {

    x = c(
        0.1, 0.5, 1, 2, 3, 4
    )

    fit = .anon_fit_model(
        x,
        "exponential"
    )

    expect_true(fit$fitted)

    expect_equal(
        fit$parameters$rate,
        1 / mean(x)
    )

    expect_equal(
        fit$loglik,
        sum(
            stats::dexp(
                x,
                fit$parameters$rate,
                log = TRUE
            )
        )
    )
})


###### 8.4. Poisson Distribution ####

test_that("Poisson MLE agrees with its analytical solution", {

    x = c(
        0, 1, 2, 3, 4, 5
    )

    fit = .anon_fit_model(
        x,
        "poisson"
    )

    expect_true(fit$fitted)

    expect_equal(
        fit$parameters$lambda,
        mean(x)
    )

    expect_equal(
        fit$loglik,
        sum(
            stats::dpois(
                x,
                mean(x),
                log = TRUE
            )
        )
    )
})


###### 8.5. Geometric Distribution ####

test_that("Geometric MLE agrees with its analytical solution", {

    x = c(
        0, 0, 1, 2, 3, 5
    )

    fit = .anon_fit_model(
        x,
        "geometric"
    )

    expect_true(fit$fitted)

    expect_equal(
        fit$parameters$prob,
        1 / (1 + mean(x))
    )

    expect_equal(
        fit$loglik,
        sum(
            stats::dgeom(
                x,
                fit$parameters$prob,
                log = TRUE
            )
        )
    )
})


###### 8.6. Bernoulli Distribution ####

test_that("Bernoulli probability is estimated correctly", {

    x = c(
        0, 1, 1, 0, 1
    )

    fit = .anon_fit_model(
        x,
        "bernoulli"
    )

    expect_true(fit$fitted)

    expect_equal(
        fit$parameters$prob,
        0.6
    )

    expect_equal(
        fit$k,
        1
    )

    expect_equal(
        fit$loglik,
        sum(
            stats::dbinom(
                x,
                size = 1,
                prob = 0.6,
                log = TRUE
            )
        )
    )
})


###### 8.7. Binomial Distribution ####

test_that("Binomial fitting uses the supplied trial count", {

    x = c(
        1, 2, 3, 4, 5, 6
    )

    fit = .anon_fit_model(
        x,
        "binomial",
        trials = 10
    )

    expect_true(fit$fitted)

    expect_equal(
        fit$parameters$size,
        10
    )

    expect_equal(
        fit$parameters$prob,
        mean(x) / 10
    )

    expect_equal(
        fit$k,
        1
    )
})


#### 9. Numerical Distribution Fitting ####

###### 9.1. Gamma Distribution ####

test_that("Gamma parameters can be recovered numerically", {

    probabilities = (
        seq_len(500) - 0.5
    ) / 500

    x = stats::qgamma(
        probabilities,
        shape = 4,
        scale = 2
    )

    fit = .anon_fit_model(
        x,
        "gamma"
    )

    expect_true(fit$fitted)

    expect_equal(
        fit$convergence,
        0
    )

    expect_lt(
        abs(fit$parameters$shape - 4),
        0.2
    )

    expect_lt(
        abs(fit$parameters$scale - 2),
        0.2
    )

    expect_true(
        is.finite(fit$loglik)
    )

    expect_lt(
        fit$cdf_distance,
        0.02
    )
})


###### 9.2. Weibull Distribution ####

test_that("Weibull parameters can be recovered numerically", {

    probabilities = (
        seq_len(500) - 0.5
    ) / 500

    x = stats::qweibull(
        probabilities,
        shape = 2,
        scale = 5
    )

    fit = .anon_fit_model(
        x,
        "weibull"
    )

    expect_true(fit$fitted)

    expect_equal(
        fit$convergence,
        0
    )

    expect_lt(
        abs(fit$parameters$shape - 2),
        0.1
    )

    expect_lt(
        abs(fit$parameters$scale - 5),
        0.1
    )
})


###### 9.3. Beta Distribution ####

test_that("Beta parameters can be recovered numerically", {

    probabilities = (
        seq_len(500) - 0.5
    ) / 500

    x = stats::qbeta(
        probabilities,
        shape1 = 2,
        shape2 = 5
    )

    fit = .anon_fit_model(
        x,
        "beta"
    )

    expect_true(fit$fitted)

    expect_equal(
        fit$convergence,
        0
    )

    expect_lt(
        abs(fit$parameters$shape1 - 2),
        0.2
    )

    expect_lt(
        abs(fit$parameters$shape2 - 5),
        0.2
    )
})


###### 9.4. Logistic Distribution ####

test_that("Logistic parameters can be recovered numerically", {

    probabilities = (
        seq_len(500) - 0.5
    ) / 500

    x = stats::qlogis(
        probabilities,
        location = 10,
        scale = 3
    )

    fit = .anon_fit_model(
        x,
        "logistic"
    )

    expect_true(fit$fitted)

    expect_lt(
        abs(fit$parameters$location - 10),
        0.1
    )

    expect_lt(
        abs(fit$parameters$scale - 3),
        0.1
    )
})


###### 9.5. Negative Binomial Distribution ####

test_that("Negative binomial parameters can be recovered", {

    probabilities = (
        seq_len(1000) - 0.5
    ) / 1000

    x = stats::qnbinom(
        probabilities,
        size = 2,
        mu = 8
    )

    fit = .anon_fit_model(
        x,
        "negative_binomial"
    )

    expect_true(fit$fitted)

    expect_equal(
        fit$parameters$mu,
        mean(x)
    )

    expect_lt(
        abs(fit$parameters$size - 2),
        0.3
    )

    expect_true(
        is.finite(fit$loglik)
    )

    expect_equal(
        fit$k,
        2
    )
})


test_that("Underdispersed counts do not force negative binomial fitting", {

    x = rep(
        c(9, 10, 11),
        times = 10
    )

    fit = .anon_fit_model(
        x,
        "negative_binomial"
    )

    expect_false(fit$fitted)

    expect_identical(
        fit$status,
        "dispersion_not_supported"
    )
})


###### 9.6. Discretised Normal Distribution ####

test_that("Discretised normal fitting supports integer data", {

    probabilities = (
        seq_len(500) - 0.5
    ) / 500

    x = round(
        stats::qnorm(
            probabilities,
            mean = 45,
            sd = 10
        )
    )

    fit = .anon_fit_model(
        x,
        "discretised_normal"
    )

    expect_true(fit$fitted)

    expect_lt(
        abs(fit$parameters$mean - 45),
        0.5
    )

    expect_lt(
        abs(fit$parameters$sd - 10),
        0.5
    )

    expect_identical(
        fit$scale,
        "discrete"
    )
})


#### 10. Constant and Invalid Variables ####

test_that("Constant models are explicitly represented", {

    fit = .anon_fit_model(
        rep(10, 20),
        "constant"
    )

    expect_true(fit$fitted)

    expect_equal(
        fit$parameters$value,
        10
    )

    expect_equal(
        fit$loglik,
        0
    )

    expect_true(
        is.na(fit$aic)
    )

    expect_true(
        is.na(fit$bic)
    )

    expect_equal(
        fit$cdf_distance,
        0
    )
})


test_that("Ordinary distributions are not forced onto constant data", {

    fit = .anon_fit_model(
        rep(1, 10),
        "normal"
    )

    expect_false(fit$fitted)

    expect_identical(
        fit$status,
        "constant_variable"
    )
})


test_that("Incompatible support is explicitly reported", {

    fit = .anon_fit_model(
        -5:5,
        "gamma"
    )

    expect_false(fit$fitted)

    expect_identical(
        fit$status,
        "incompatible_support"
    )

    expect_null(
        fit$parameters
    )
})


test_that("Insufficient observations are reported", {

    fit = .anon_fit_model(
        c(1, 2, NA, Inf),
        "normal"
    )

    expect_false(fit$fitted)

    expect_identical(
        fit$status,
        "insufficient_observations"
    )

    expect_equal(
        fit$n,
        2
    )
})


#### 11. Goodness-of-Fit Diagnostics ####

test_that("Maximum CDF distance is bounded between zero and one", {

    fit = .anon_fit_model(
        c(1, 2, 3, 4, 5, 6),
        "normal"
    )

    expect_gte(
        fit$cdf_distance,
        0
    )

    expect_lte(
        fit$cdf_distance,
        1
    )
})


test_that("Discrete CDF diagnostics respect probability masses", {

    x = rep(
        c(0, 1),
        each = 50
    )

    fit = .anon_fit_model(
        x,
        "bernoulli"
    )

    expect_equal(
        fit$cdf_distance,
        0
    )
})


#### 12. Model Comparison and Selection ####

test_that("AIC selects the best successful model", {

    probabilities = (
        seq_len(500) - 0.5
    ) / 500

    x = stats::qnorm(
        probabilities,
        mean = 0,
        sd = 2
    )

    fits = list(
        normal = .anon_fit_model(
            x,
            "normal"
        ),

        logistic = .anon_fit_model(
            x,
            "logistic"
        )
    )

    selected = .anon_fitting_select_model(
        fits,
        criterion = "AIC"
    )

    expect_identical(
        selected$model,
        "normal"
    )

    expect_equal(
        selected$aic,
        min(
            fits$normal$aic,
            fits$logistic$aic
        )
    )
})


test_that("BIC selection is supported", {

    first = list(
        model = "first",
        scale = "continuous",
        n = 100,
        fitted = TRUE,
        aic = 100,
        bic = 120
    )

    second = list(
        model = "second",
        scale = "continuous",
        n = 100,
        fitted = TRUE,
        aic = 105,
        bic = 110
    )

    fits = list(
        first,
        second
    )

    expect_identical(
        .anon_fitting_select_model(
            fits,
            "AIC"
        )$model,
        "first"
    )

    expect_identical(
        .anon_fitting_select_model(
            fits,
            "BIC"
        )$model,
        "second"
    )
})


test_that("Continuous and discrete likelihoods are not compared", {

    x = 1:10

    fits = list(
        normal = .anon_fit_model(
            x,
            "normal"
        ),

        poisson = .anon_fit_model(
            x,
            "poisson"
        )
    )

    expect_null(
        .anon_fitting_select_model(fits)
    )
})


test_that("Models fitted to different sample sizes are not compared", {

    fits = list(
        .anon_fit_model(
            1:10,
            "normal"
        ),

        .anon_fit_model(
            1:20,
            "normal"
        )
    )

    expect_null(
        .anon_fitting_select_model(fits)
    )
})


test_that("Unsuccessful models are not selected", {

    fit = .anon_fit_model(
        -5:5,
        "gamma"
    )

    expect_null(
        .anon_fitting_select_model(
            list(fit)
        )
    )
})


#### 13. Individual Variable Fitting ####

test_that("Eligible continuous variables receive fitted models", {

    x = c(
        10.5, 12.5, 17.5,
        20.5, 25.5, 30.5
    )

    result = .anon_fit_variable(
        x = x,
        variable = "income",
        type = "continuous"
    )

    expect_true(result$fitted)

    expect_identical(
        result$status,
        "fitted"
    )

    expect_true(
        is.list(result$selected)
    )

    expect_equal(
        sum(result$comparison$selected),
        1
    )

    expect_equal(
        result$n_used,
        length(x)
    )

    expect_equal(
        result$n_excluded,
        0
    )
})


test_that("Proportions with boundary observations are not silently altered", {

    result = .anon_fit_variable(
        x = c(
            0, 0.1, 0.2,
            0.5, 0.8, 1
        ),
        variable = "rate",
        type = "proportion"
    )

    expect_false(result$fitted)

    expect_identical(
        result$status,
        "no_suitable_model"
    )

    expect_null(
        result$selected
    )
})


test_that("Invalid counts are not silently rounded", {

    result = .anon_fit_variable(
        x = c(
            0, 1, 2, 2.5, 3, 4
        ),
        variable = "children",
        type = "count"
    )

    expect_false(result$fitted)

    expect_identical(
        result$status,
        "invalid_variable_support"
    )
})


test_that("Missing and infinite values are excluded from estimation", {

    result = .anon_fit_variable(
        x = c(
            1:10, NA, Inf, -Inf
        ),
        variable = "income",
        type = "continuous"
    )

    expect_equal(
        result$n_total,
        13
    )

    expect_equal(
        result$n_used,
        10
    )

    expect_equal(
        result$n_excluded,
        3
    )

    expect_true(result$fitted)
})


test_that("Nominal and ordinal fitting is deferred", {

    for (type in c("nominal", "ordinal")) {

        result = .anon_fit_variable(
            x = factor(
                rep(c("A", "B", "C"), 10)
            ),
            variable = "group",
            type = type
        )

        expect_false(result$fitted)

        expect_identical(
            result$status,
            "categorical_model_deferred"
        )
    }
})


test_that("Potential identifiers cannot be fitted", {

    result = .anon_fit_variable(
        x = 1:100,
        variable = "id",
        type = "continuous",
        potential_identifier = TRUE
    )

    expect_false(result$fitted)

    expect_identical(
        result$status,
        "identifier_excluded"
    )

    expect_null(
        result$selected
    )

    expect_length(
        result$fits,
        0
    )
})


#### 14. Dataset-Level Model Fitting ####

###### 14.1. Example Data ####

fitting_test_data = function() {

    data.frame(
        id = 1:100,

        income = rep(
            c(10.5, 20.5, 30.5, 40.5, 50.5),
            times = 20
        ),

        children = rep(
            c(0L, 1L, 2L, 3L),
            times = 25
        ),

        employed = rep(
            c(TRUE, FALSE),
            times = 50
        ),

        country = factor(
            rep(
                c("Germany", "France"),
                each = 50
            )
        ),

        education = ordered(
            rep(
                c("Low", "High"),
                each = 50
            ),
            levels = c("Low", "High")
        )
    )
}


###### 14.2. Model Fitting Structure ####

test_that("Dataset fitting returns the expected structure", {

    data = fitting_test_data()

    result = .anon_fit_data(data)

    expect_s3_class(
        result,
        "anonymiser_model_fitting"
    )

    expect_named(
        result,
        c(
            "status",
            "models",
            "summary",
            "counts",
            "configuration",
            "privacy"
        )
    )

    expect_identical(
        names(result$models),
        names(data)
    )

    expect_equal(
        nrow(result$summary),
        ncol(data)
    )

    expect_equal(
        result$counts$n_variables,
        ncol(data)
    )

    expect_equal(
        result$counts$n_fitted +
            result$counts$n_not_fitted,
        ncol(data)
    )
})


###### 14.3. Identifier Protection ####

test_that("Dataset model fitting protects identifier variables", {

    result = .anon_fit_data(
        fitting_test_data()
    )

    expect_false(
        result$models$id$fitted
    )

    expect_identical(
        result$models$id$status,
        "identifier_excluded"
    )

    expect_null(
        result$models$id$selected
    )
})


test_that("Manual typing cannot bypass identifier fitting protection", {

    result = .anon_fit_data(
        fitting_test_data(),
        types = list(
            id = "continuous"
        )
    )

    expect_false(
        result$models$id$fitted
    )

    expect_null(
        result$models$id$selected
    )
})


###### 14.4. Known Binomial Trial Counts ####

test_that("Named binomial trials are supported", {

    result = .anon_fit_data(
        fitting_test_data(),
        trials = c(
            children = 5
        )
    )

    expect_true(
        "binomial" %in%
            result$models$children$candidates
    )

    expect_equal(
        result$models$children$fits$binomial$
            parameters$size,
        5
    )
})


test_that("Invalid named trial specifications are rejected", {

    data = fitting_test_data()

    expect_error(
        .anon_fit_data(
            data,
            trials = c(unknown = 5)
        )
    )

    expect_error(
        .anon_fit_data(
            data,
            trials = 5
        )
    )

    expect_error(
        .anon_fit_data(
            data,
            trials = c(children = 0)
        )
    )
})


###### 14.5. Privacy Metadata ####

test_that("Fitted models remain local-only statistical objects", {

    result = .anon_fit_data(
        fitting_test_data()
    )

    expect_true(
        result$privacy$local_only
    )

    expect_true(
        result$privacy$aggregate_only
    )

    expect_true(
        result$privacy$potential_identifiers_excluded
    )

    expect_false(
        result$privacy$raw_observations_retained
    )

    expect_false(
        result$privacy$empirical_resampling_used
    )

    expect_false(
        result$privacy$differential_privacy
    )

    expect_false(
        result$privacy$safe_for_external_release
    )

    expect_false(
        "data" %in% names(result)
    )
})


###### 14.6. Original Data Preservation ####

test_that("Model fitting does not alter original observations", {

    data = fitting_test_data()

    original = data

    result = .anon_fit_data(data)

    expect_identical(
        data,
        original
    )
})


###### 14.7. Deterministic Model Fitting ####

test_that("Model fitting is deterministic", {

    data = fitting_test_data()

    first = .anon_fit_data(data)

    second = .anon_fit_data(data)

    expect_identical(
        first,
        second
    )
})


###### 14.8. No Random Number Generation ####

test_that("Model estimation does not consume random numbers", {

    set.seed(123)

    original_seed = .Random.seed

    result = .anon_fit_data(
        fitting_test_data()
    )

    expect_identical(
        .Random.seed,
        original_seed
    )
})