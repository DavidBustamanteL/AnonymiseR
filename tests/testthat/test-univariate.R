######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Generation Configuration ####

test_that("Default univariate configuration is valid", {

    config = .anon_univariate_config()

    expect_false(
        config$allow_constant
    )

    expect_identical(
        config$on_failure,
        "omit"
    )
})


test_that("Custom univariate configuration is supported", {

    config = .anon_univariate_config(
        allow_constant = TRUE,
        on_failure = "error"
    )

    expect_true(
        config$allow_constant
    )

    expect_identical(
        config$on_failure,
        "error"
    )
})


test_that("Invalid generation configurations are rejected", {

    expect_error(
        .anon_univariate_config(
            allow_constant = NA
        )
    )

    expect_error(
        .anon_univariate_config(
            allow_constant = "yes"
        )
    )

    expect_error(
        .anon_univariate_config(
            on_failure = "invalid"
        )
    )
})


#### 2. Generation Test Helpers ####

univariate_test_model = function(
    model,
    parameters
) {

    list(
        model = model,
        parameters = parameters,
        status = "fitted",
        fitted = TRUE
    )
}


univariate_test_data = function() {

    data.frame(
        id = 1:100,

        income = rep(
            c(10.5, 20.5, 30.5, 40.5, 50.5),
            times = 20
        ),

        height = rep(
            c(150.2, 160.3, 170.4, 180.5, 190.6),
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


#### 3. Sample Size Validation ####

test_that("Valid synthetic sample sizes are accepted", {

    expect_silent(
        .anon_univariate_validate_n(1)
    )

    expect_silent(
        .anon_univariate_validate_n(100)
    )

    expect_silent(
        .anon_univariate_validate_n(1000L)
    )
})


test_that("Invalid synthetic sample sizes are rejected", {

    invalid = list(
        0,
        -1,
        2.5,
        NA_real_,
        Inf,
        "100",
        c(10, 20),
        NULL
    )

    for (n in invalid) {

        expect_error(
            .anon_univariate_validate_n(n)
        )
    }
})


#### 4. Seed Management ####

test_that("Explicit seeds permit reproducible generation", {

    fit = univariate_test_model(
        "normal",
        list(
            mean = 10,
            sd = 2
        )
    )

    first = .anon_generate_model(
        fit,
        n = 100,
        seed = 123
    )

    second = .anon_generate_model(
        fit,
        n = 100,
        seed = 123
    )

    expect_identical(
        first$values,
        second$values
    )
})


test_that("Different seeds produce different observations", {

    fit = univariate_test_model(
        "normal",
        list(
            mean = 10,
            sd = 2
        )
    )

    first = .anon_generate_model(
        fit,
        n = 100,
        seed = 123
    )

    second = .anon_generate_model(
        fit,
        n = 100,
        seed = 456
    )

    expect_false(
        identical(
            first$values,
            second$values
        )
    )
})


test_that("Explicit seeds restore the caller's RNG state", {

    set.seed(999)

    original_seed = .Random.seed

    fit = univariate_test_model(
        "normal",
        list(
            mean = 10,
            sd = 2
        )
    )

    result = .anon_generate_model(
        fit,
        n = 100,
        seed = 123
    )

    expect_identical(
        .Random.seed,
        original_seed
    )
})


test_that("Generation without an explicit seed advances the RNG", {

    set.seed(123)

    original_seed = .Random.seed

    fit = univariate_test_model(
        "normal",
        list(
            mean = 10,
            sd = 2
        )
    )

    result = .anon_generate_model(
        fit,
        n = 100
    )

    expect_false(
        identical(
            .Random.seed,
            original_seed
        )
    )
})


test_that("Seed state is restored after an error", {

    set.seed(123)

    original_seed = .Random.seed

    expect_error(
        .anon_univariate_with_seed(
            seed = 456,

            fun = function() {

                stats::rnorm(10)

                stop("Test error")
            }
        ),
        "Test error"
    )

    expect_identical(
        .Random.seed,
        original_seed
    )
})


#### 5. Distribution Parameter Validation ####

###### 5.1. Required Parameters ####

test_that("All implemented models have defined parameters", {

    models =
        .anon_fitting_supported_models()

    for (model in models) {

        expect_gt(
            length(
                .anon_univariate_required_parameters(
                    model
                )
            ),
            0
        )
    }
})


###### 5.2. Invalid Parameter Structures ####

test_that("Invalid parameter structures are rejected", {

    expect_false(
        .anon_univariate_validate_parameters(
            "normal",
            list(mean = 0)
        )
    )

    expect_false(
        .anon_univariate_validate_parameters(
            "normal",
            list(
                mean = 0,
                sd = 1,
                extra = 2
            )
        )
    )

    expect_false(
        .anon_univariate_validate_parameters(
            "normal",
            list(
                mean = "zero",
                sd = 1
            )
        )
    )

    expect_false(
        .anon_univariate_validate_parameters(
            "normal",
            list(
                mean = NA_real_,
                sd = 1
            )
        )
    )

    expect_false(
        .anon_univariate_validate_parameters(
            "normal",
            list(
                mean = 0,
                sd = Inf
            )
        )
    )

    expect_false(
        .anon_univariate_validate_parameters(
            "unknown",
            list(value = 1)
        )
    )
})


###### 5.3. Invalid Distribution Parameters ####

test_that("Invalid distribution parameters are rejected", {

    cases = list(

        list(
            "normal",
            list(mean = 0, sd = -1)
        ),

        list(
            "lognormal",
            list(meanlog = 0, sdlog = 0)
        ),

        list(
            "gamma",
            list(shape = -1, scale = 2)
        ),

        list(
            "weibull",
            list(shape = 2, scale = 0)
        ),

        list(
            "logistic",
            list(location = 0, scale = -1)
        ),

        list(
            "beta",
            list(shape1 = 0, shape2 = 2)
        ),

        list(
            "exponential",
            list(rate = 0)
        ),

        list(
            "poisson",
            list(lambda = -1)
        ),

        list(
            "negative_binomial",
            list(size = 0, mu = 5)
        ),

        list(
            "negative_binomial",
            list(size = 2, mu = -5)
        ),

        list(
            "geometric",
            list(prob = 0)
        ),

        list(
            "bernoulli",
            list(prob = 1.5)
        ),

        list(
            "binomial",
            list(size = 2.5, prob = 0.5)
        ),

        list(
            "binomial",
            list(size = 5, prob = -0.5)
        ),

        list(
            "discretised_normal",
            list(mean = 0, sd = 0)
        )
    )

    for (case in cases) {

        expect_false(
            .anon_univariate_validate_parameters(
                model = case[[1]],
                parameters = case[[2]]
            )
        )
    }
})


#### 6. Continuous Distribution Generation ####

test_that("All continuous models generate valid observations", {

    models = list(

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
            scale = 2
        ),

        beta = list(
            shape1 = 2,
            shape2 = 5
        )
    )

    for (model in names(models)) {

        fit = univariate_test_model(
            model,
            models[[model]]
        )

        result = .anon_generate_model(
            fit,
            n = 1000,
            seed = 123
        )

        expect_true(
            result$generated
        )

        expect_identical(
            result$status,
            "generated"
        )

        expect_equal(
            result$n_requested,
            1000
        )

        expect_equal(
            result$n_generated,
            1000
        )

        expect_length(
            result$values,
            1000
        )

        expect_true(
            all(is.finite(result$values))
        )

        expect_false(
            anyNA(result$values)
        )
    }
})


###### 6.1. Normal Moment Recovery ####

test_that("Generated normal observations recover theoretical moments", {

    fit = univariate_test_model(
        "normal",
        list(
            mean = 100,
            sd = 15
        )
    )

    result = .anon_generate_model(
        fit,
        n = 20000,
        seed = 123
    )

    expect_lt(
        abs(
            mean(result$values) - 100
        ),
        0.6
    )

    expect_lt(
        abs(
            stats::sd(result$values) - 15
        ),
        0.6
    )
})


###### 6.2. Positive Continuous Support ####

test_that("Positive distributions generate positive observations", {

    models = list(

        lognormal = list(
            meanlog = 2,
            sdlog = 0.5
        ),

        gamma = list(
            shape = 3,
            scale = 2
        ),

        weibull = list(
            shape = 2,
            scale = 5
        ),

        exponential = list(
            rate = 1
        )
    )

    for (model in names(models)) {

        result = .anon_generate_model(
            univariate_test_model(
                model,
                models[[model]]
            ),
            n = 1000,
            seed = 123
        )

        expect_true(
            all(result$values > 0)
        )
    }
})


###### 6.3. Beta Distribution Support ####

test_that("Beta observations remain between zero and one", {

    fit = univariate_test_model(
        "beta",
        list(
            shape1 = 2,
            shape2 = 5
        )
    )

    result = .anon_generate_model(
        fit,
        n = 1000,
        seed = 123
    )

    expect_true(
        all(result$values > 0)
    )

    expect_true(
        all(result$values < 1)
    )

    expect_lt(
        abs(
            mean(result$values) - 2 / 7
        ),
        0.03
    )
})


#### 7. Discrete Distribution Generation ####

test_that("All discrete models generate valid integer-valued observations", {

    models = list(

        poisson = list(
            lambda = 5
        ),

        negative_binomial = list(
            size = 2,
            mu = 8
        ),

        geometric = list(
            prob = 0.5
        ),

        binomial = list(
            size = 10,
            prob = 0.4
        ),

        bernoulli = list(
            prob = 0.7
        ),

        discretised_normal = list(
            mean = 0,
            sd = 5
        )
    )

    for (model in names(models)) {

        fit = univariate_test_model(
            model,
            models[[model]]
        )

        result = .anon_generate_model(
            fit,
            n = 1000,
            seed = 123
        )

        expect_true(
            result$generated
        )

        expect_equal(
            result$n_generated,
            1000
        )

        expect_true(
            all(
                result$values ==
                    floor(result$values)
            )
        )

        expect_true(
            all(is.finite(result$values))
        )

        expect_false(
            anyNA(result$values)
        )
    }
})


###### 7.1. Poisson Moment Recovery ####

test_that("Poisson observations recover theoretical moments", {

    fit = univariate_test_model(
        "poisson",
        list(lambda = 5)
    )

    result = .anon_generate_model(
        fit,
        n = 20000,
        seed = 123
    )

    expect_true(
        all(result$values >= 0)
    )

    expect_lt(
        abs(
            mean(result$values) - 5
        ),
        0.15
    )

    expect_lt(
        abs(
            stats::var(result$values) - 5
        ),
        0.3
    )
})


###### 7.2. Negative Binomial Moment Recovery ####

test_that("Negative binomial observations recover theoretical moments", {

    fit = univariate_test_model(
        "negative_binomial",
        list(
            mu = 8,
            size = 2
        )
    )

    result = .anon_generate_model(
        fit,
        n = 20000,
        seed = 123
    )

    expected_variance = 8 + 8^2 / 2

    expect_true(
        all(result$values >= 0)
    )

    expect_lt(
        abs(
            mean(result$values) - 8
        ),
        0.3
    )

    expect_lt(
        abs(
            stats::var(result$values) -
                expected_variance
        ),
        3
    )
})


###### 7.3. Binomial Support ####

test_that("Binomial observations respect the known trial count", {

    fit = univariate_test_model(
        "binomial",
        list(
            size = 10,
            prob = 0.4
        )
    )

    result = .anon_generate_model(
        fit,
        n = 1000,
        seed = 123
    )

    expect_true(
        all(
            result$values >= 0 &
                result$values <= 10
        )
    )

    expect_lt(
        abs(
            mean(result$values) - 4
        ),
        0.2
    )
})


###### 7.4. Bernoulli Probability Recovery ####

test_that("Bernoulli observations recover the fitted probability", {

    fit = univariate_test_model(
        "bernoulli",
        list(prob = 0.75)
    )

    result = .anon_generate_model(
        fit,
        n = 10000,
        seed = 123
    )

    expect_true(
        all(
            result$values %in% c(0, 1)
        )
    )

    expect_lt(
        abs(
            mean(result$values) - 0.75
        ),
        0.03
    )
})


###### 7.5. Discretised Normal Support ####

test_that("Discretised normal observations support negative integers", {

    fit = univariate_test_model(
        "discretised_normal",
        list(
            mean = 0,
            sd = 5
        )
    )

    result = .anon_generate_model(
        fit,
        n = 1000,
        seed = 123
    )

    expect_true(
        any(result$values < 0)
    )

    expect_true(
        any(result$values > 0)
    )

    expect_true(
        all(
            result$values ==
                floor(result$values)
        )
    )
})


#### 8. Constant Generation Protection ####

test_that("Constant generation is blocked by default", {

    fit = univariate_test_model(
        "constant",
        list(value = 42)
    )

    result = .anon_generate_model(
        fit,
        n = 100
    )

    expect_false(
        result$generated
    )

    expect_null(
        result$values
    )

    expect_identical(
        result$status,
        "constant_protected"
    )
})


test_that("Constant generation requires explicit authorisation", {

    fit = univariate_test_model(
        "constant",
        list(value = 42)
    )

    result = .anon_generate_model(
        fit,
        n = 100,

        config = .anon_univariate_config(
            allow_constant = TRUE
        )
    )

    expect_true(
        result$generated
    )

    expect_equal(
        result$values,
        rep(42, 100)
    )
})


#### 9. Invalid Generation Results ####

test_that("Unfitted models cannot generate observations", {

    fit = list(
        model = "normal",
        fitted = FALSE
    )

    result = .anon_generate_model(
        fit,
        n = 100
    )

    expect_false(
        result$generated
    )

    expect_identical(
        result$status,
        "model_not_fitted"
    )

    expect_null(
        result$values
    )
})


test_that("Invalid estimated parameters prevent generation", {

    fit = univariate_test_model(
        "normal",
        list(
            mean = 10,
            sd = -1
        )
    )

    result = .anon_generate_model(
        fit,
        n = 100
    )

    expect_false(
        result$generated
    )

    expect_identical(
        result$status,
        "invalid_parameters"
    )

    expect_equal(
        result$n_generated,
        0
    )
})


test_that("Non-finite or incorrectly sized outputs are rejected", {

    parameters = list(
        mean = 0,
        sd = 1
    )

    invalid = list(
        NULL,
        c(1, 2),
        c(1, NA, 3),
        c(1, Inf, 3),
        c(1, NaN, 3)
    )

    for (values in invalid) {

        expect_false(
            .anon_univariate_validate_output(
                values = values,
                n = 3,
                model = "normal",
                parameters = parameters
            )
        )
    }
})


#### 10. Variable Class Restoration ####

###### 10.1. Logical Restoration ####

test_that("Logical variables are restored correctly", {

    result =
        .anon_univariate_restore_binary(
            values = c(0, 1, 1, 0),
            template = c(TRUE, FALSE)
        )

    expect_identical(
        result,
        c(FALSE, TRUE, TRUE, FALSE)
    )
})


###### 10.2. Factor Restoration ####

test_that("Binary factors preserve declared levels", {

    template = factor(
        c("No", "Yes"),
        levels = c("No", "Yes")
    )

    result =
        .anon_univariate_restore_binary(
            values = c(0, 1, 1, 0),
            template = template
        )

    expect_true(
        is.factor(result)
    )

    expect_identical(
        levels(result),
        levels(template)
    )

    expect_identical(
        as.character(result),
        c("No", "Yes", "Yes", "No")
    )
})


###### 10.3. Numeric Binary Restoration ####

test_that("Numerical binary variables preserve their original coding", {

    result =
        .anon_univariate_restore_binary(
            values = c(0, 1, 1, 0),
            template = c(10L, 20L)
        )

    expect_identical(
        result,
        c(10L, 20L, 20L, 10L)
    )
})


###### 10.4. Character Binary Restoration ####

test_that("Character binary variables preserve category coding", {

    result =
        .anon_univariate_restore_binary(
            values = c(0, 1, 1, 0),
            template = c("B", "A")
        )

    expect_identical(
        result,
        c("A", "B", "B", "A")
    )
})


###### 10.5. Integer Restoration ####

test_that("Integer storage is restored when no precision is lost", {

    result =
        .anon_univariate_restore_numeric(
            values = c(1, 2, 3),
            template = 1:10
        )

    expect_identical(
        result,
        c(1L, 2L, 3L)
    )
})


test_that("Fractional observations are not silently rounded", {

    result =
        .anon_univariate_restore_numeric(
            values = c(1.5, 2.5),
            template = 1:10
        )

    expect_identical(
        result,
        c(1.5, 2.5)
    )
})


test_that("Integers outside R storage limits are not converted to NA", {

    values = c(
        .Machine$integer.max + 1,
        .Machine$integer.max + 2
    )

    result =
        .anon_univariate_restore_numeric(
            values = values,
            template = 1:10
        )

    expect_equal(
        result,
        values
    )

    expect_false(
        anyNA(result)
    )

    expect_true(
        is.double(result)
    )
})


###### 10.6. Date Restoration ####

test_that("Dates retain their supported R class", {

    result =
        .anon_univariate_restore_date(
            c(0, 1, 2)
        )

    expect_s3_class(
        result,
        "Date"
    )

    expect_equal(
        result,
        as.Date(
            c(
                "1970-01-01",
                "1970-01-02",
                "1970-01-03"
            )
        )
    )
})


###### 10.7. Datetime Restoration ####

test_that("Datetime restoration preserves the time zone", {

    template = as.POSIXct(
        "2025-01-01 12:00:00",
        tz = "UTC"
    )

    result =
        .anon_univariate_restore_datetime(
            values = c(0, 3600, 7200),
            template = template
        )

    expect_s3_class(
        result,
        "POSIXct"
    )

    expect_identical(
        attr(result, "tzone"),
        "UTC"
    )

    expect_equal(
        as.numeric(result),
        c(0, 3600, 7200)
    )
})


###### 10.8. Duration Restoration ####

test_that("Duration restoration preserves original time units", {

    template = as.difftime(
        c(1, 2, 3),
        units = "hours"
    )

    result =
        .anon_univariate_restore_duration(
            values = c(3600, 7200, 10800),
            template = template
        )

    expect_s3_class(
        result,
        "difftime"
    )

    expect_identical(
        units(result),
        "hours"
    )

    expect_equal(
        as.numeric(result),
        c(1, 2, 3)
    )
})


#### 11. Individual Variable Generation ####

test_that("Fitted numerical variables generate new observations", {

    original = rep(
        c(10.5, 20.5, 30.5, 40.5),
        times = 25
    )

    fitted = .anon_fit_variable(
        x = original,
        variable = "income",
        type = "continuous"
    )

    result = .anon_generate_variable(
        template = original,
        fitted = fitted,
        n = 50,
        seed = 123
    )

    expect_true(
        result$generated
    )

    expect_equal(
        result$n_generated,
        50
    )

    expect_true(
        result$class_preserved
    )

    expect_true(
        result$storage_preserved
    )

    expect_true(
        is.numeric(result$values)
    )

    expect_false(
        all(result$values %in% original)
    )
})


test_that("Fitted logical variables retain their class", {

    original = rep(
        c(TRUE, FALSE),
        times = 50
    )

    fitted = .anon_fit_variable(
        x = original,
        variable = "employed",
        type = "binary"
    )

    result = .anon_generate_variable(
        template = original,
        fitted = fitted,
        n = 50,
        seed = 123
    )

    expect_true(
        result$generated
    )

    expect_true(
        is.logical(result$values)
    )

    expect_true(
        result$class_preserved
    )

    expect_true(
        result$storage_preserved
    )
})


test_that("Identifier variables cannot be generated through fitted models", {

    original = 1:100

    fitted = .anon_fit_variable(
        x = original,
        variable = "id",
        type = "continuous",
        potential_identifier = TRUE
    )

    result = .anon_generate_variable(
        template = original,
        fitted = fitted,
        n = 50,
        seed = 123
    )

    expect_false(
        result$generated
    )

    expect_identical(
        result$status,
        "identifier_excluded"
    )

    expect_null(
        result$values
    )
})


#### 12. Dataset Variable Selection ####

test_that("All variables are selected by default", {

    data = univariate_test_data()

    expect_identical(
        .anon_univariate_selection(data),
        names(data)
    )
})


test_that("Explicit selection preserves original column ordering", {

    data = univariate_test_data()

    result = .anon_univariate_selection(
        data = data,
        variables = c(
            "employed",
            "income"
        )
    )

    expect_identical(
        result,
        c(
            "income",
            "employed"
        )
    )
})


test_that("Generation variable selections correctly validated", {

    data = univariate_test_data()

    expect_error(
        .anon_univariate_selection(
            data,
            variables = "unknown"
        )
    )

    expect_identical(
        .anon_univariate_selection(
            data,
            variables = c(
                "income",
                "income"
            )
        ),
        "income"
    )
})


#### 13. Dataset-Level Generation ####

###### 13.1. Synthetic Dataset Structure ####

test_that("Univariate generation returns the expected structure", {

    result = .anon_generate_univariate(
        data = univariate_test_data(),
        n = 50,
        seed = 123
    )

    expect_s3_class(
        result,
        "anonymiser_univariate_generation"
    )

    expect_named(
        result,
        c(
            "status",
            "data",
            "summary",
            "counts",
            "configuration",
            "generation",
            "privacy"
        )
    )

    expect_s3_class(
        result$data,
        "data.frame"
    )

    expect_s3_class(
        result$summary,
        "data.frame"
    )

    expect_equal(
        nrow(result$data),
        50
    )

    expect_equal(
        nrow(result$summary),
        7
    )

    expect_identical(
        result$status,
        "partially_generated"
    )
})


###### 13.2. Synthetic Sample Sizes ####

test_that("Smaller synthetic samples can be generated", {

    result = .anon_generate_univariate(
        data = univariate_test_data(),
        n = 25,
        variables = "income",
        seed = 123
    )

    expect_equal(
        dim(result$data),
        c(25, 1)
    )
})


test_that("Larger synthetic samples can be generated", {

    result = .anon_generate_univariate(
        data = univariate_test_data(),
        n = 250,
        variables = "income",
        seed = 123
    )

    expect_equal(
        dim(result$data),
        c(250, 1)
    )

    expect_equal(
        result$counts$n_requested,
        250
    )
})


test_that("Single-observation synthetic samples are supported", {

    result = .anon_generate_univariate(
        data = univariate_test_data(),
        n = 1,
        variables = "income",
        seed = 123
    )

    expect_equal(
        dim(result$data),
        c(1, 1)
    )
})


###### 13.3. Selective Generation ####

test_that("Only requested eligible variables are generated", {

    result = .anon_generate_univariate(
        data = univariate_test_data(),
        n = 50,
        variables = c(
            "income",
            "employed"
        ),
        seed = 123
    )

    expect_identical(
        names(result$data),
        c("income", "employed")
    )

    expect_identical(
        result$status,
        "generated"
    )

    expect_equal(
        result$counts$n_variables_generated,
        2
    )

    expect_equal(
        result$counts$n_variables_not_requested,
        5
    )
})


test_that("Unselected original columns are not copied", {

    result = .anon_generate_univariate(
        data = univariate_test_data(),
        n = 100,
        variables = "income",
        seed = 123
    )

    expect_identical(
        names(result$data),
        "income"
    )

    expect_false(
        "id" %in% names(result$data)
    )

    expect_false(
        "country" %in% names(result$data)
    )
})


###### 13.4. Identifier Protection ####

test_that("Potential identifiers are excluded from generated datasets", {

    result = .anon_generate_univariate(
        data = univariate_test_data(),
        n = 50,
        seed = 123
    )

    expect_false(
        "id" %in% names(result$data)
    )

    id = result$summary[
        result$summary$variable == "id",
        ,
        drop = FALSE
    ]

    expect_false(
        id$generated
    )

    expect_identical(
        id$status,
        "identifier_excluded"
    )
})


test_that("Manual typing does not bypass identifier protection", {

    result = .anon_generate_univariate(
        data = univariate_test_data(),
        types = list(
            id = "continuous"
        ),
        variables = "id",
        n = 50,
        seed = 123
    )

    expect_equal(
        nrow(result$data),
        0
    )

    expect_equal(
        ncol(result$data),
        0
    )

    expect_identical(
        result$status,
        "not_generated"
    )
})


###### 13.5. Deferred Categorical Generation ####

test_that("Nominal and ordinal variables are not silently resampled", {

    result = .anon_generate_univariate(
        data = univariate_test_data(),
        variables = c(
            "country",
            "education"
        ),
        n = 50,
        seed = 123
    )

    expect_equal(
        ncol(result$data),
        0
    )

    expect_identical(
        result$status,
        "not_generated"
    )

    requested = result$summary[
        result$summary$variable %in%
            c("country", "education"),
        ,
        drop = FALSE
    ]

    expect_true(
        all(
            requested$status ==
                "categorical_model_deferred"
        )
    )
})


###### 13.6. Empty Variable Selection ####

test_that("An empty explicit selection generates no variables", {

    result = .anon_generate_univariate(
        data = univariate_test_data(),
        variables = character(0),
        n = 50,
        seed = 123
    )

    expect_identical(
        result$status,
        "not_requested"
    )

    expect_equal(
        ncol(result$data),
        0
    )

    expect_equal(
        result$counts$n_variables_requested,
        0
    )
})


###### 13.7. Expected Failure Handling ####

test_that("Strict generation reports unsuccessful variables", {

    expect_error(
        .anon_generate_univariate(
            data = univariate_test_data(),
            variables = "id",
            n = 50,

            config = .anon_univariate_config(
                on_failure = "error"
            )
        ),

        "Synthetic generation failed"
    )
})


###### 13.8. Missingness Handling ####

test_that("Missingness is not generated at this stage", {

    data = univariate_test_data()

    data$income[1:10] = NA

    result = .anon_generate_univariate(
        data = data,
        variables = "income",
        n = 100,
        seed = 123
    )

    expect_false(
        anyNA(result$data)
    )

    expect_false(
        result$generation$missingness_generated
    )
})


###### 13.9. Synthetic Dataset Reproducibility ####

test_that("Synthetic datasets are reproducible with fixed seeds", {

    data = univariate_test_data()

    first = .anon_generate_univariate(
        data = data,
        n = 50,
        seed = 123
    )

    second = .anon_generate_univariate(
        data = data,
        n = 50,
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


###### 13.10. Independent Random Draws ####

test_that("Identical modelled columns do not receive identical random draws", {

    data = data.frame(

        x = rep(
            c(10.5, 20.5, 30.5, 40.5),
            times = 25
        ),

        y = rep(
            c(10.5, 20.5, 30.5, 40.5),
            times = 25
        )
    )

    result = .anon_generate_univariate(
        data = data,
        n = 100,
        seed = 123
    )

    expect_equal(
        ncol(result$data),
        2
    )

    expect_false(
        identical(
            result$data$x,
            result$data$y
        )
    )

    expect_false(
        result$generation$dependence_preserved
    )
})


###### 13.11. Generation Count Consistency ####

test_that("Generation counts agree with the synthetic dataset", {

    result = .anon_generate_univariate(
        data = univariate_test_data(),
        n = 50,
        seed = 123
    )

    expect_equal(
        result$counts$n_generated,
        nrow(result$data)
    )

    expect_equal(
        result$counts$n_variables_generated,
        ncol(result$data)
    )

    expect_equal(
        result$counts$n_variables_generated +
            result$counts$n_variables_failed +
            result$counts$n_variables_not_requested,
        result$counts$n_variables
    )

    expect_equal(
        sum(result$summary$generated),
        ncol(result$data)
    )
})


###### 13.12. Privacy Metadata ####

test_that("Generated data are not declared automatically anonymous", {

    result = .anon_generate_univariate(
        data = univariate_test_data(),
        n = 50,
        seed = 123
    )

    expect_true(
        result$privacy$local_only
    )

    expect_false(
        result$privacy$original_columns_copied
    )

    expect_false(
        result$privacy$empirical_resampling_used
    )

    expect_true(
        result$privacy$potential_identifiers_excluded
    )

    expect_false(
        result$privacy$constant_reproduction_allowed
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


###### 13.13. Original Data Preservation ####

test_that("Synthetic generation does not modify original data", {

    data = univariate_test_data()

    original = data

    result = .anon_generate_univariate(
        data = data,
        n = 50,
        seed = 123
    )

    expect_identical(
        data,
        original
    )
})


###### 13.14. Dataset-Level RNG Preservation ####

test_that("Explicit dataset seeds restore the ordinary RNG state", {

    set.seed(999)

    original_seed = .Random.seed

    result = .anon_generate_univariate(
        data = univariate_test_data(),
        n = 50,
        seed = 123
    )

    expect_identical(
        .Random.seed,
        original_seed
    )
})