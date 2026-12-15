#### 1. Dataset Validation ####

test_that("Valid data frames are accepted", {

    data = data.frame(
        x = 1:10,
        y = letters[1:10]
    )

    expect_true(
        .anon_validate_data(data)
    )

})


test_that("Invalid dataset types are rejected", {

    invalid_data = list(
        NULL,
        1:10,
        matrix(1:10),
        list(x = 1:10),
        "data"
    )

    for (value in invalid_data) {

        expect_error(
            .anon_validate_data(value),
            class = "anonymiser_error"
        )

    }

})


test_that("Empty datasets are rejected", {

    expect_error(
        .anon_validate_data(
            data.frame(x = numeric(0))
        ),
        "ANON-S302"
    )

    data = data.frame(
        row.names = 1:5
    )

    expect_error(
        .anon_validate_data(data),
        "ANON-S303"
    )

})


test_that("Single-observation datasets are accepted", {

    expect_true(
        .anon_validate_data(
            data.frame(x = 1)
        )
    )

})


test_that("Single-variable datasets are accepted", {

    expect_true(
        .anon_validate_data(
            data.frame(x = 1:100)
        )
    )

})


test_that("Data frame subclasses are accepted", {

    data = data.frame(
        x = 1:5
    )

    class(data) = c(
        "custom_dataframe",
        "data.frame"
    )

    expect_true(
        .anon_validate_data(data)
    )

})


###### 1.1. Missing and Special Values ####

test_that("Missing observations are accepted", {

    data = data.frame(
        x = c(1, NA, 3),
        y = c("A", NA, "B")
    )

    expect_true(
        .anon_validate_data(data)
    )

})


test_that("Entirely missing columns are accepted", {

    data = data.frame(
        x = rep(NA_real_, 10),
        y = rep(NA_character_, 10)
    )

    expect_true(
        .anon_validate_data(data)
    )

})


test_that("Constant columns are accepted", {

    data = data.frame(
        x = rep(5, 10),
        y = rep("A", 10)
    )

    expect_true(
        .anon_validate_data(data)
    )

})


test_that("Infinite and NaN values are accepted", {

    data = data.frame(
        x = c(1, Inf, -Inf, NaN, NA)
    )

    expect_true(
        .anon_validate_data(data)
    )

})


#### 2. Column Validation ####

###### 2.1. Column Names ####

test_that("Duplicated column names are rejected", {

    data = data.frame(
        x = 1:5,
        y = 6:10
    )

    names(data) = c("x", "x")

    expect_error(
        .anon_validate_data(data),
        "ANON-S306"
    )

})


test_that("Empty column names are rejected", {

    data = data.frame(
        x = 1:5
    )

    names(data) = ""

    expect_error(
        .anon_validate_data(data),
        "ANON-S305"
    )

})


test_that("Missing column names are rejected", {

    data = data.frame(
        x = 1:5
    )

    names(data) = NA_character_

    expect_error(
        .anon_validate_data(data),
        "ANON-S305"
    )

})


test_that("Whitespace-only column names are rejected", {

    data = data.frame(
        x = 1:5
    )

    names(data) = "   "

    expect_error(
        .anon_validate_data(data),
        "ANON-S305"
    )

})


test_that("Non-standard column names are accepted", {

    data = data.frame(
        "Annual Income" = 1:5,
        "Age (Years)" = 6:10,
        check.names = FALSE
    )

    expect_true(
        .anon_validate_data(data)
    )

})


###### 2.2. Supported Column Types ####

test_that("Common statistical variable types are accepted", {

    data = data.frame(
        continuous = c(1.2, 2.5, 3.7),
        discrete = c(1L, 2L, 3L),
        categorical = factor(c("A", "B", "A")),
        ordinal = ordered(c("Low", "High", "Low")),
        binary = c(TRUE, FALSE, TRUE),
        text = c("A", "B", "C"),
        date = as.Date("2026-01-01") + 0:2,
        datetime = as.POSIXct(
            "2026-01-01 12:00:00",
            tz = "UTC"
        ) + 0:2,
        duration = as.difftime(
            1:3,
            units = "hours"
        )
    )

    expect_true(
        .anon_validate_data(data)
    )

})


###### 2.3. Unsupported Column Structures ####

test_that("List columns are rejected", {

    data = data.frame(
        x = 1:3
    )

    data$list_column = list(
        1:2,
        3:4,
        5:6
    )

    expect_error(
        .anon_validate_data(data),
        "ANON-S308"
    )

})


test_that("Matrix columns are rejected", {

    data = data.frame(
        x = 1:3
    )

    data$matrix_column = matrix(
        1:6,
        nrow = 3
    )

    expect_error(
        .anon_validate_data(data),
        "ANON-S307"
    )

})


test_that("Complex variables are rejected", {

    data = data.frame(
        x = c(1 + 2i, 3 + 4i)
    )

    expect_error(
        .anon_validate_data(data),
        "ANON-S309"
    )

})


test_that("Raw variables are rejected", {

    data = data.frame(
        x = 1:3
    )

    data$raw_column = as.raw(1:3)

    expect_error(
        .anon_validate_data(data),
        "ANON-S309"
    )

})


#### 3. Sample Size Validation ####

test_that("NULL sample size uses the original sample size", {

    data = data.frame(
        x = 1:100
    )

    expect_identical(
        .anon_validate_n(NULL, data),
        100L
    )

})


test_that("Smaller sample sizes are accepted", {

    data = data.frame(
        x = 1:100
    )

    expect_identical(
        .anon_validate_n(10, data),
        10L
    )

})


test_that("Larger sample sizes are accepted", {

    data = data.frame(
        x = 1:100
    )

    expect_identical(
        .anon_validate_n(1000, data),
        1000L
    )

})


test_that("A sample size of one is accepted", {

    data = data.frame(
        x = 1:100
    )

    expect_identical(
        .anon_validate_n(1, data),
        1L
    )

})


test_that("Invalid sample sizes are rejected", {

    data = data.frame(
        x = 1:100
    )

    invalid_n = list(
        0,
        -1,
        1.5,
        NA_real_,
        NaN,
        Inf,
        -Inf,
        "100",
        TRUE,
        numeric(0),
        c(10, 20),
        .Machine$integer.max + 1
    )

    for (value in invalid_n) {

        expect_error(
            .anon_validate_n(value, data),
            "ANON-S310"
        )

    }

})


#### 4. Random Seed Validation ####

test_that("NULL seed is accepted", {

    expect_null(
        .anon_validate_seed(NULL)
    )

})


test_that("Valid random seeds are accepted", {

    expect_identical(
        .anon_validate_seed(123),
        123L
    )

    expect_identical(
        .anon_validate_seed(0),
        0L
    )

    expect_identical(
        .anon_validate_seed(.Machine$integer.max),
        .Machine$integer.max
    )

})


test_that("Invalid random seeds are rejected", {

    invalid_seeds = list(
        -1,
        1.5,
        NA_real_,
        NaN,
        Inf,
        -Inf,
        "123",
        TRUE,
        numeric(0),
        c(1, 2),
        .Machine$integer.max + 1
    )

    for (value in invalid_seeds) {

        expect_error(
            .anon_validate_seed(value),
            "ANON-S311"
        )

    }

})


#### 5. Argument Choice Validation ####

test_that("Valid argument choices are accepted", {

    expect_identical(
        .anon_validate_choice(
            value = "auto",
            choices = c("auto", "normal", "gamma"),
            argument = "method"
        ),
        "auto"
    )

})


test_that("Invalid argument choices are rejected", {

    invalid_choices = list(
        NULL,
        NA_character_,
        "",
        "invalid",
        "AUTO",
        "norm",
        123,
        c("auto", "normal")
    )

    for (value in invalid_choices) {

        expect_error(
            .anon_validate_choice(
                value = value,
                choices = c("auto", "normal", "gamma"),
                argument = "method"
            ),
            "ANON-S312"
        )

    }

})


#### 6. Logical Argument Validation ####

test_that("Valid logical arguments are accepted", {

    expect_true(
        .anon_validate_logical(
            TRUE,
            "preserve_missing"
        )
    )

    expect_false(
        .anon_validate_logical(
            FALSE,
            "preserve_missing"
        )
    )

})


test_that("Invalid logical arguments are rejected", {

    invalid_values = list(
        NULL,
        NA,
        0,
        1,
        "TRUE",
        "FALSE",
        logical(0),
        c(TRUE, FALSE)
    )

    for (value in invalid_values) {

        expect_error(
            .anon_validate_logical(
                value,
                "preserve_missing"
            ),
            "ANON-S313"
        )

    }

})


#### 7. Numerical Argument Validation ####

test_that("Valid numerical arguments are accepted", {

    expect_equal(
        .anon_validate_numeric(
            value = 2.5,
            argument = "alpha"
        ),
        2.5
    )

})


test_that("Numerical boundaries are enforced", {

    expect_error(
        .anon_validate_numeric(
            value = -1,
            argument = "alpha",
            minimum = 0
        ),
        "ANON-S314"
    )

    expect_error(
        .anon_validate_numeric(
            value = 11,
            argument = "alpha",
            maximum = 10
        ),
        "ANON-S314"
    )

})


test_that("Integer restrictions are enforced", {

    expect_equal(
        .anon_validate_numeric(
            value = 5,
            argument = "iterations",
            integer = TRUE
        ),
        5
    )

    expect_error(
        .anon_validate_numeric(
            value = 5.5,
            argument = "iterations",
            integer = TRUE
        ),
        "ANON-S314"
    )

})


test_that("NULL handling is configurable", {

    expect_null(
        .anon_validate_numeric(
            value = NULL,
            argument = "alpha",
            allow_null = TRUE
        )
    )

    expect_error(
        .anon_validate_numeric(
            value = NULL,
            argument = "alpha"
        ),
        "ANON-S314"
    )

})


test_that("Infinite numerical arguments are configurable", {

    expect_equal(
        .anon_validate_numeric(
            value = Inf,
            argument = "upper",
            finite = FALSE
        ),
        Inf
    )

    expect_error(
        .anon_validate_numeric(
            value = Inf,
            argument = "alpha"
        ),
        "ANON-S314"
    )

})


test_that("Invalid numerical arguments are rejected", {

    invalid_values = list(
        NA_real_,
        NaN,
        "1",
        TRUE,
        numeric(0),
        c(1, 2)
    )

    for (value in invalid_values) {

        expect_error(
            .anon_validate_numeric(
                value = value,
                argument = "alpha"
            ),
            "ANON-S314"
        )

    }

})


#### 8. Probability Validation ####

test_that("Valid probabilities are accepted", {

    for (value in c(0, 0.1, 0.5, 0.9, 1)) {

        expect_equal(
            .anon_validate_probability(
                value = value,
                argument = "probability"
            ),
            value
        )

    }

})


test_that("Probability endpoints can be excluded", {

    expect_error(
        .anon_validate_probability(
            value = 0,
            argument = "probability",
            allow_zero = FALSE
        ),
        "ANON-S315"
    )

    expect_error(
        .anon_validate_probability(
            value = 1,
            argument = "probability",
            allow_one = FALSE
        ),
        "ANON-S315"
    )

})


test_that("Invalid probabilities are rejected", {

    invalid_values = list(
        NULL,
        -0.1,
        1.1,
        NA_real_,
        NaN,
        Inf,
        -Inf,
        "0.5",
        TRUE,
        numeric(0),
        c(0.2, 0.8)
    )

    for (value in invalid_values) {

        expect_error(
            .anon_validate_probability(
                value = value,
                argument = "probability"
            ),
            "ANON-S315"
        )

    }

})


#### 9. Numerical Boundary Validation ####

test_that("Valid boundaries are accepted", {

    expect_equal(
        .anon_validate_bounds(
            lower = 0,
            upper = 100
        ),
        c(
            lower = 0,
            upper = 100
        )
    )

})


test_that("Infinite boundaries are accepted when permitted", {

    expect_equal(
        .anon_validate_bounds(
            lower = -Inf,
            upper = Inf
        ),
        c(
            lower = -Inf,
            upper = Inf
        )
    )

})


test_that("Infinite boundaries can be rejected", {

    expect_error(
        .anon_validate_bounds(
            lower = -Inf,
            upper = 100,
            allow_infinite = FALSE
        ),
        "ANON-S316"
    )

})


test_that("Reversed boundaries are rejected", {

    expect_error(
        .anon_validate_bounds(
            lower = 100,
            upper = 0
        ),
        "ANON-S316"
    )

})


test_that("Equal boundaries are configurable", {

    expect_error(
        .anon_validate_bounds(
            lower = 5,
            upper = 5
        ),
        "ANON-S316"
    )

    expect_equal(
        .anon_validate_bounds(
            lower = 5,
            upper = 5,
            allow_equal = TRUE
        ),
        c(
            lower = 5,
            upper = 5
        )
    )

})


test_that("Invalid boundary types are rejected", {

    invalid_values = list(
        NULL,
        NA_real_,
        NaN,
        "0",
        TRUE,
        numeric(0),
        c(1, 2)
    )

    for (value in invalid_values) {

        expect_error(
            .anon_validate_bounds(
                lower = value,
                upper = 100
            ),
            "ANON-S316"
        )

        expect_error(
            .anon_validate_bounds(
                lower = 0,
                upper = value
            ),
            "ANON-S316"
        )

    }

})


#### 10. Combined Input Validation ####

test_that("Combined validation returns correct metadata", {

    data = data.frame(
        x = 1:100,
        y = rep("A", 100)
    )

    result = .anon_validate_inputs(
        data = data,
        n = 50,
        seed = 123
    )

    expect_identical(
        result$n,
        50L
    )

    expect_identical(
        result$seed,
        123L
    )

    expect_equal(
        result$n_original,
        100
    )

    expect_equal(
        result$p_original,
        2
    )

    expect_identical(
        result$variables,
        c("x", "y")
    )

})


test_that("Combined validation applies default values", {

    data = data.frame(
        x = 1:10
    )

    result = .anon_validate_inputs(data)

    expect_equal(
        result$n,
        10
    )

    expect_null(
        result$seed
    )

})


test_that("Combined validation does not modify input data", {

    data = data.frame(
        x = c(1, 2, NA),
        y = factor(c("A", "B", "A"))
    )

    original = data

    .anon_validate_inputs(
        data = data,
        n = 100,
        seed = 123
    )

    expect_identical(
        data,
        original
    )

})


test_that("Combined validation does not retain original data", {

    data = data.frame(
        x = 1:10
    )

    result = .anon_validate_inputs(data)

    expect_false(
        "data" %in% names(result)
    )

    expect_false(
        any(vapply(
            result,
            is.data.frame,
            logical(1)
        ))
    )

})


test_that("Input validation does not alter the random seed", {

    set.seed(123)

    original_seed = .Random.seed

    data = data.frame(
        x = 1:10
    )

    .anon_validate_inputs(
        data = data,
        n = 100,
        seed = 456
    )

    expect_identical(
        .Random.seed,
        original_seed
    )

})


#### 11. Condition Metadata ####

test_that("Validation errors contain machine-readable metadata", {

    data = data.frame(
        x = 1:5,
        y = 6:10
    )

    names(data) = c("income", "income")

    result = tryCatch(

        .anon_validate_data(data),

        anonymiser_error = function(e) e
    )

    expect_s3_class(
        result,
        "anonymiser_error"
    )

    expect_identical(
        result$code,
        "ANON-S306"
    )

    expect_identical(
        result$details$variables,
        "income"
    )

})


test_that("Argument errors identify the invalid argument", {

    result = tryCatch(

        .anon_validate_probability(
            value = 2,
            argument = "probability"
        ),

        anonymiser_error = function(e) e
    )

    expect_identical(
        result$code,
        "ANON-S315"
    )

    expect_identical(
        result$details$argument,
        "probability"
    )

})