#### 1. Test Data ####

profiling_test_data = function() {

    data.frame(

        id = 1:100,

        age = rep(
            20:39,
            5
        ),

        income = seq(
            10000.5,
            50000.5,
            length.out = 100
        ),

        children = rep(
            0:4,
            20
        ),

        employed = rep(
            c(TRUE, FALSE),
            50
        ),

        country = factor(

            rep(
                c("Germany", "France"),
                50
            ),

            levels = c(
                "Germany",
                "France",
                "Spain"
            )
        ),

        education = ordered(

            rep(
                c("Low", "Medium", "High", "High"),
                25
            ),

            levels = c(
                "Low",
                "Medium",
                "High"
            )
        ),

        proportion = rep(
            c(0, 0.25, 0.5, 0.75, 1),
            20
        )
    )
}


#### 2. Profiling Configuration ####

test_that("Default quantile probabilities are defined", {

    expect_identical(

        .anon_profile_quantile_probs(),

        c(
            0.01,
            0.05,
            0.10,
            0.25,
            0.50,
            0.75,
            0.90,
            0.95,
            0.99
        )
    )

})


test_that("Quantile probabilities are sorted and deduplicated", {

    expect_identical(

        .anon_validate_quantile_probs(
            c(0.9, 0.1, 0.5, 0.1)
        ),

        c(0.1, 0.5, 0.9)
    )

})


test_that("Invalid quantile probabilities are rejected", {

    invalid = list(

        NULL,

        numeric(0),

        -0.1,

        1.1,

        NA_real_,

        Inf,

        "0.5",

        TRUE,

        matrix(0.5)
    )

    for (value in invalid) {

        expect_error(

            .anon_validate_quantile_probs(value),

            "ANON-M401"
        )

    }

})


test_that("Default profiling configuration is correct", {

    config = .anon_profile_config()

    expect_identical(
        config$quantile_type,
        7L
    )

    expect_identical(
        config$rare_count,
        5L
    )

    expect_equal(
        config$rare_probability,
        0.01
    )

    expect_identical(
        config$max_discrete_levels,
        100L
    )

})


#### 3. Numerical Observation Handling ####

test_that("Only finite numerical observations are retained", {

    x = c(
        1, 2, NA, NaN, Inf, -Inf, 3
    )

    expect_identical(

        .anon_finite_values(x),

        c(1, 2, 3)
    )

})


test_that("Numerical observation counts are correct", {

    x = c(
        1, 2, NA, NaN, Inf, -Inf, 3
    )

    result = .anon_numeric_observation_counts(x)

    expect_equal(result$n, 7)

    expect_equal(result$n_missing, 2)

    expect_equal(result$n_nan, 1)

    expect_equal(result$n_observed, 5)

    expect_equal(result$n_infinite, 2)

    expect_equal(result$n_positive_infinite, 1)

    expect_equal(result$n_negative_infinite, 1)

    expect_equal(result$n_finite, 3)

    expect_equal(result$missing_rate, 2 / 7)

})


test_that("Non-numerical finite-value inputs are rejected", {

    expect_error(

        .anon_finite_values(
            c("A", "B")
        ),

        "ANON-M402"
    )

})


#### 4. Statistical Moments ####

###### 4.1. Skewness ####

test_that("Symmetric observations have zero skewness", {

    expect_equal(

        .anon_skewness(
            c(-2, -1, 0, 1, 2)
        ),

        0,

        tolerance = 1e-12
    )

})


test_that("Skewness correctly identifies asymmetry", {

    expect_gt(

        .anon_skewness(
            c(1, 1, 1, 10)
        ),

        0
    )

    expect_lt(

        .anon_skewness(
            c(-10, -1, -1, -1)
        ),

        0
    )

})


test_that("Adjusted skewness matches known results", {

    expect_equal(

        .anon_skewness(
            c(1, 1, 1, 2)
        ),

        2,

        tolerance = 1e-12
    )

})


test_that("Undefined skewness returns NA", {

    expect_true(
        is.na(.anon_skewness(numeric(0)))
    )

    expect_true(
        is.na(.anon_skewness(c(1, 2)))
    )

    expect_true(
        is.na(.anon_skewness(rep(5, 10)))
    )

})


###### 4.2. Kurtosis ####

test_that("Adjusted excess kurtosis matches known results", {

    expect_equal(

        .anon_kurtosis(
            c(1, 2, 3, 4, 5)
        ),

        -1.2,

        tolerance = 1e-12
    )

})


test_that("Undefined kurtosis returns NA", {

    expect_true(
        is.na(.anon_kurtosis(numeric(0)))
    )

    expect_true(
        is.na(.anon_kurtosis(c(1, 2, 3)))
    )

    expect_true(
        is.na(.anon_kurtosis(rep(5, 10)))
    )

})


###### 4.3. Coefficient of Variation ####

test_that("Coefficient of variation is correctly calculated", {

    x = c(1, 2, 3, 4, 5)

    expect_equal(

        .anon_coefficient_variation(x),

        stats::sd(x) / mean(x)
    )

})


test_that("Undefined coefficients of variation return NA", {

    expect_true(
        is.na(.anon_coefficient_variation(c(0, 0)))
    )

    expect_true(
        is.na(.anon_coefficient_variation(c(-1, 2)))
    )

    expect_true(
        is.na(.anon_coefficient_variation(1))
    )

})


###### 4.4. Dispersion Ratio ####

test_that("Dispersion ratios are correctly calculated", {

    x = c(0, 1, 2, 3, 4)

    expect_equal(

        .anon_dispersion_ratio(x),

        stats::var(x) / mean(x)
    )

})


test_that("Undefined dispersion ratios return NA", {

    expect_true(
        is.na(.anon_dispersion_ratio(c(0, 0)))
    )

    expect_true(
        is.na(.anon_dispersion_ratio(c(-1, 2)))
    )

    expect_true(
        is.na(.anon_dispersion_ratio(1))
    )

})


#### 5. Quantile Profiling ####

test_that("Numerical quantiles match base R type seven", {

    x = 1:100

    probs = c(0.1, 0.5, 0.9)

    result = .anon_profile_quantiles(

        x = x,

        probs = probs
    )

    expect_equal(

        result$probability,

        probs
    )

    expect_equal(

        result$value,

        stats::quantile(
            x,
            probs = probs,
            type = 7,
            names = FALSE
        )
    )

})


test_that("All-missing numerical quantiles are undefined", {

    result = .anon_profile_quantiles(

        c(NA_real_, NA_real_)
    )

    expect_equal(
        nrow(result),
        9
    )

    expect_true(
        all(is.na(result$value))
    )

})


test_that("Constant numerical quantiles retain the constant value", {

    result = .anon_profile_quantiles(

        rep(10, 100)
    )

    expect_true(
        all(result$value == 10)
    )

})


#### 6. Numerical Support ####

test_that("Numerical support characteristics are correct", {

    result = .anon_profile_numeric_support(

        c(-2, -1, 0, 1, 2)
    )

    expect_equal(result$minimum, -2)

    expect_equal(result$maximum, 2)

    expect_equal(result$range, 4)

    expect_false(result$positive)

    expect_false(result$non_negative)

    expect_false(result$bounded_01)

    expect_true(result$integer_valued)

    expect_equal(result$n_zero, 1)

    expect_equal(result$n_negative, 2)

    expect_equal(result$n_positive, 2)

    expect_equal(result$zero_rate, 0.2)

    expect_equal(result$negative_rate, 0.4)

    expect_equal(result$positive_rate, 0.4)

})


test_that("Bounded numerical values are recognised", {

    result = .anon_profile_numeric_support(

        c(0, 0.25, 0.5, 1)
    )

    expect_true(result$bounded_01)

    expect_true(result$non_negative)

    expect_false(result$integer_valued)

})


test_that("Empty numerical support is handled correctly", {

    result = .anon_profile_numeric_support(

        c(NA_real_, Inf)
    )

    expect_true(is.na(result$minimum))

    expect_true(is.na(result$maximum))

    expect_true(is.na(result$positive))

    expect_true(is.na(result$zero_rate))

    expect_equal(result$n_zero, 0)

})


#### 7. General Numerical Profiling ####

test_that("Numerical profile agrees with base R statistics", {

    x = c(1, 2, 3, 4, 5, NA, Inf)

    finite = 1:5

    result = .anon_profile_numeric(x)

    expect_equal(
        result$central$mean,
        mean(finite)
    )

    expect_equal(
        result$central$median,
        stats::median(finite)
    )

    expect_equal(
        result$dispersion$variance,
        stats::var(finite)
    )

    expect_equal(
        result$dispersion$sd,
        stats::sd(finite)
    )

    expect_equal(
        result$dispersion$mad,
        stats::mad(finite)
    )

    expect_equal(
        result$dispersion$iqr,
        stats::IQR(finite)
    )

    expect_equal(
        result$counts$n_missing,
        1
    )

    expect_equal(
        result$counts$n_infinite,
        1
    )

})


test_that("Constant numerical profiles are handled correctly", {

    result = .anon_profile_numeric(

        rep(10, 100)
    )

    expect_equal(result$central$mean, 10)

    expect_equal(result$dispersion$variance, 0)

    expect_equal(result$dispersion$sd, 0)

    expect_equal(result$dispersion$iqr, 0)

    expect_equal(result$dispersion$mad, 0)

    expect_true(result$distinct$constant)

    expect_true(is.na(result$shape$skewness))

    expect_true(is.na(result$shape$excess_kurtosis))

})


test_that("All-missing numerical profiles are handled correctly", {

    result = .anon_profile_numeric(

        rep(NA_real_, 10)
    )

    expect_equal(result$counts$n_finite, 0)

    expect_equal(result$counts$n_missing, 10)

    expect_true(is.na(result$central$mean))

    expect_true(is.na(result$dispersion$variance))

    expect_equal(result$distinct$n_distinct, 0)

    expect_false(result$distinct$constant)

})


test_that("Single numerical observations retain valid location statistics", {

    result = .anon_profile_numeric(5)

    expect_equal(result$central$mean, 5)

    expect_equal(result$central$median, 5)

    expect_true(is.na(result$dispersion$variance))

    expect_true(is.na(result$dispersion$sd))

    expect_true(result$distinct$constant)

})


#### 8. Entropy and Concentration ####

test_that("Uniform probabilities have correct entropy", {

    probabilities = rep(0.25, 4)

    expect_equal(

        .anon_shannon_entropy(probabilities),

        log(4)
    )

    expect_equal(

        .anon_normalised_entropy(probabilities),

        1
    )

    expect_equal(

        .anon_hhi(probabilities),

        0.25
    )

    expect_equal(

        .anon_effective_categories(probabilities),

        4
    )

})


test_that("Concentrated probabilities have correct entropy", {

    probabilities = c(1, 0, 0, 0)

    expect_equal(

        .anon_shannon_entropy(probabilities),

        0
    )

    expect_equal(

        .anon_normalised_entropy(probabilities),

        0
    )

    expect_equal(

        .anon_hhi(probabilities),

        1
    )

    expect_equal(

        .anon_effective_categories(probabilities),

        1
    )

})


test_that("Single-category normalised entropy is zero", {

    expect_equal(

        .anon_normalised_entropy(1),

        0
    )

})


test_that("Empty probability vectors return undefined statistics", {

    expect_true(

        is.na(
            .anon_shannon_entropy(numeric(0))
        )
    )

    expect_true(

        is.na(
            .anon_hhi(numeric(0))
        )
    )

    expect_true(

        is.na(
            .anon_normalised_entropy(numeric(0))
        )
    )

})


test_that("Invalid probability vectors are rejected", {

    invalid = list(

        c(0.2, 0.2),

        c(0.8, 0.8),

        c(-0.2, 1.2),

        c(NA_real_, 1),

        c(Inf, 0),

        c("0.5", "0.5")
    )

    for (value in invalid) {

        expect_error(

            .anon_validate_probability_vector(value),

            "ANON-M403"
        )

    }

})


#### 9. Categorical Frequencies ####

test_that("Categorical counts and probabilities are correct", {

    x = c(
        "A", "A", "A", "B", NA
    )

    result = .anon_profile_frequencies(x)

    expect_identical(
        result$category,
        c("A", "B")
    )

    expect_equal(
        result$count,
        c(3, 1)
    )

    expect_equal(
        result$probability,
        c(0.75, 0.25)
    )

})


test_that("Declared unused factor levels are retained", {

    x = factor(

        c("A", "A", "B"),

        levels = c("A", "B", "C")
    )

    result = .anon_profile_frequencies(x)

    expect_identical(
        result$category,
        c("A", "B", "C")
    )

    expect_equal(
        result$count,
        c(2, 1, 0)
    )

    expect_equal(
        result$probability,
        c(2 / 3, 1 / 3, 0)
    )

    expect_false(
        result$observed[3]
    )

    expect_false(
        result$rare[3]
    )

})


test_that("Rare categories are correctly identified", {

    x = c(

        rep("A", 95),

        rep("B", 4),

        "C"
    )

    config = .anon_profile_config(

        rare_count = 5,

        rare_probability = 0.01
    )

    result = .anon_profile_frequencies(

        x = x,

        config = config
    )

    expect_identical(

        result$category[result$rare],

        c("B", "C")
    )

})


test_that("Rare probability thresholds are configurable", {

    x = c(

        rep("A", 95),

        rep("B", 5)
    )

    config = .anon_profile_config(

        rare_count = 1,

        rare_probability = 0.1
    )

    result = .anon_profile_frequencies(

        x = x,

        config = config
    )

    expect_identical(

        result$category[result$rare],

        "B"
    )

})


test_that("All-missing factors retain declared levels", {

    x = factor(

        rep(NA_character_, 10),

        levels = c("A", "B")
    )

    result = .anon_profile_frequencies(x)

    expect_equal(
        result$count,
        c(0, 0)
    )

    expect_true(
        all(is.na(result$probability))
    )

    expect_false(
        any(result$rare)
    )

})


test_that("All-missing character variables have empty frequency tables", {

    result = .anon_profile_frequencies(

        rep(NA_character_, 10)
    )

    expect_equal(
        nrow(result),
        0
    )

    expect_equal(
        ncol(result),
        5
    )

})


#### 10. Categorical Profiles ####

test_that("Categorical profiles retain concentration statistics", {

    result = .anon_profile_categorical(

        rep(c("A", "B"), 50)
    )

    expect_equal(
        result$categories$n_categories,
        2
    )

    expect_equal(
        result$concentration$entropy,
        log(2)
    )

    expect_equal(
        result$concentration$hhi,
        0.5
    )

    expect_equal(
        result$concentration$effective_categories,
        2
    )

    expect_equal(
        result$concentration$maximum_probability,
        0.5
    )

})


test_that("Categorical profiles correctly summarise rare observations", {

    result = .anon_profile_categorical(

        c(
            rep("A", 95),
            rep("B", 4),
            "C"
        )
    )

    expect_equal(
        result$rare$n_categories,
        2
    )

    expect_equal(
        result$rare$n_observations,
        5
    )

    expect_equal(
        result$rare$probability_mass,
        0.05
    )

})


#### 11. Continuous Profiling ####

test_that("Continuous profiles contain numerical statistics", {

    result = .anon_profile_continuous(

        c(1.2, 2.5, 3.7)
    )

    expect_true(
        is.list(result$numeric)
    )

    expect_equal(

        result$numeric$central$mean,

        mean(c(1.2, 2.5, 3.7))
    )

})


#### 12. Discrete Profiling ####

test_that("Discrete profiles retain low-cardinality frequencies", {

    result = .anon_profile_discrete(

        rep(1:5, 20)
    )

    expect_true(
        result$discrete$frequencies_available
    )

    expect_equal(
        result$discrete$n_distinct,
        5
    )

    expect_equal(
        result$discrete$frequencies$count,
        rep(20, 5)
    )

})


test_that("High-cardinality discrete support is not retained completely", {

    config = .anon_profile_config(

        max_discrete_levels = 10
    )

    result = .anon_profile_discrete(

        x = 1:100,

        config = config
    )

    expect_false(
        result$discrete$frequencies_available
    )

    expect_null(
        result$discrete$frequencies
    )

    expect_equal(
        result$discrete$n_distinct,
        100
    )

})


#### 13. Count Profiling ####

test_that("Count profiles calculate dispersion ratios", {

    x = rep(0:4, 20)

    result = .anon_profile_count(x)

    expect_equal(

        result$count$dispersion_ratio,

        stats::var(x) / mean(x)
    )

    expect_equal(

        result$count$observed_zero_probability,

        mean(x == 0)
    )

})


test_that("Count profiles compare observed and Poisson zero probabilities", {

    x = c(

        rep(0, 80),

        rep(10, 20)
    )

    result = .anon_profile_count(x)

    expect_equal(

        result$count$poisson_zero_probability,

        exp(-mean(x))
    )

    expect_equal(

        result$count$zero_probability_difference,

        mean(x == 0) - exp(-mean(x))
    )

    expect_gt(

        result$count$zero_probability_difference,

        0
    )

})


#### 14. Binary Profiling ####

test_that("Logical binary profiles contain outcome probabilities", {

    x = c(

        rep(TRUE, 70),

        rep(FALSE, 30)
    )

    result = .anon_profile_binary(x)

    expect_identical(

        result$binary$failure,

        "FALSE"
    )

    expect_identical(

        result$binary$success,

        "TRUE"
    )

    expect_equal(result$binary$n_failure, 30)

    expect_equal(result$binary$n_success, 70)

    expect_equal(result$binary$probability, 0.7)

    expect_true(
        result$binary$outcome_mapping_available
    )

})


test_that("Numeric binary profiling correctly handles zero and one", {

    result = .anon_profile_binary(

        c(0, 0, 0, 1)
    )

    expect_equal(
        result$binary$probability,
        0.25
    )

    expect_identical(
        result$binary$success,
        "1"
    )

})


test_that("Factor binary profiling respects factor level order", {

    x = factor(

        c("Yes", "Yes", "No"),

        levels = c("No", "Yes")
    )

    result = .anon_profile_binary(x)

    expect_identical(
        result$binary$success,
        "Yes"
    )

    expect_equal(
        result$binary$probability,
        2 / 3
    )

})


test_that("Undetermined binary outcomes remain undefined", {

    result = .anon_profile_binary(

        rep("A", 10)
    )

    expect_false(
        result$binary$outcome_mapping_available
    )

    expect_true(
        is.na(result$binary$probability)
    )

})


test_that("More than two binary categories are rejected", {

    expect_error(

        .anon_profile_binary(
            c("A", "B", "C")
        ),

        "ANON-M405"
    )

})


#### 15. Nominal Profiling ####

test_that("Nominal profiles contain category frequencies", {

    result = .anon_profile_nominal(

        c("A", "A", "B", "C")
    )

    expect_equal(

        result$categorical$frequencies$count,

        c(2, 1, 1)
    )

    expect_equal(

        result$categorical$frequencies$probability,

        c(0.5, 0.25, 0.25)
    )

})


#### 16. Ordinal Profiling ####

test_that("Ordinal profiles preserve declared category order", {

    x = ordered(

        c("Low", "Medium", "High", "High"),

        levels = c("Low", "Medium", "High")
    )

    result = .anon_profile_ordinal(x)

    expect_identical(

        result$ordinal$frequencies$category,

        c("Low", "Medium", "High")
    )

    expect_equal(

        result$ordinal$frequencies$rank,

        1:3
    )

    expect_equal(

        result$ordinal$frequencies$cumulative_probability,

        c(0.25, 0.5, 1)
    )

    expect_true(
        result$ordinal$declared_order
    )

})


test_that("Numeric ordinal categories follow numerical order", {

    result = .anon_profile_ordinal(

        c(1, 2, 10, 10)
    )

    expect_identical(

        result$ordinal$frequencies$category,

        c("1", "2", "10")
    )

})


#### 17. Proportion Profiling ####

test_that("Proportion profiles identify boundary masses", {

    x = c(
        0, 0, 0.25, 0.5, 0.75, 1
    )

    result = .anon_profile_proportion(x)

    expect_equal(result$proportion$n_zero, 2)

    expect_equal(result$proportion$n_one, 1)

    expect_equal(result$proportion$n_interior, 3)

    expect_equal(
        result$proportion$probability_zero,
        2 / 6
    )

    expect_equal(
        result$proportion$probability_one,
        1 / 6
    )

    expect_equal(
        result$proportion$probability_interior,
        3 / 6
    )

    expect_equal(

        result$proportion$interior$central$mean,

        0.5
    )

})


test_that("Boundary-only proportions have undefined interior moments", {

    result = .anon_profile_proportion(

        c(0, 0, 1, 1)
    )

    expect_equal(
        result$proportion$n_interior,
        0
    )

    expect_true(

        is.na(
            result$proportion$interior$central$mean
        )
    )

})


test_that("Invalid proportions are rejected", {

    expect_error(

        .anon_profile_proportion(
            c(0.5, 1.5)
        ),

        "ANON-M406"
    )

})


#### 18. Temporal Profiling ####

test_that("Date profiles retain numerical date representations", {

    x = as.Date(

        c(
            "2020-01-01",
            "2020-01-05",
            "2020-01-10"
        )
    )

    result = .anon_profile_date(x)

    expect_identical(
        result$temporal$type,
        "date"
    )

    expect_identical(
        result$temporal$unit,
        "days"
    )

    expect_equal(
        result$numeric$support$range,
        9
    )

    expect_equal(

        result$numeric$central$mean,

        mean(as.numeric(x))
    )

})


test_that("Datetime profiles retain timezone metadata", {

    x = as.POSIXct(

        c(
            "2020-01-01 10:00:00",
            "2020-01-01 11:00:00"
        ),

        tz = "UTC"
    )

    result = .anon_profile_datetime(x)

    expect_identical(
        result$temporal$type,
        "datetime"
    )

    expect_identical(
        result$temporal$timezone,
        "UTC"
    )

    expect_equal(
        result$numeric$support$range,
        3600
    )

})


test_that("Duration profiles retain original measurement units", {

    x = as.difftime(

        c(1, 2, 3),

        units = "hours"
    )

    result = .anon_profile_duration(x)

    expect_identical(
        result$temporal$unit,
        "hours"
    )

    expect_equal(
        result$numeric$central$mean,
        2
    )

})


#### 19. Text Profiling ####

test_that("Text profiles retain structural characteristics", {

    x = c(

        "hello world",

        "",

        "another example",

        NA_character_
    )

    result = .anon_profile_text(x)

    expect_equal(result$text$n, 4)

    expect_equal(result$text$n_observed, 3)

    expect_equal(result$text$n_missing, 1)

    expect_equal(result$text$n_empty, 1)

    expect_equal(result$text$n_with_whitespace, 2)

    expect_false(result$text$raw_text_retained)

})


test_that("Text profiles do not retain original text", {

    x = c(

        "PRIVATE_ORIGINAL_TEXT_123",

        "OTHER_PRIVATE_TEXT_456"
    )

    result = .anon_profile_text(x)

    output = paste(

        capture.output(str(result)),

        collapse = "\n"
    )

    expect_false(

        grepl(

            "PRIVATE_ORIGINAL_TEXT_123",

            output,

            fixed = TRUE
        )
    )

    expect_false(

        grepl(

            "OTHER_PRIVATE_TEXT_456",

            output,

            fixed = TRUE
        )
    )

})


#### 20. Identifier Profiling ####

test_that("Identifier profiles correctly calculate repetition patterns", {

    x = c(

        "ID-A",

        "ID-A",

        "ID-B",

        "ID-C",

        "ID-C",

        "ID-C",

        NA
    )

    result = .anon_profile_identifier(x)

    expect_equal(result$identifier$n, 7)

    expect_equal(result$identifier$n_observed, 6)

    expect_equal(result$identifier$n_missing, 1)

    expect_equal(result$identifier$n_distinct, 3)

    expect_equal(result$identifier$n_repeated_identifiers, 2)

    expect_equal(result$identifier$n_singleton_identifiers, 1)

    expect_equal(
        result$identifier$n_observations_with_repeated_ids,
        5
    )

    expect_equal(
        result$identifier$maximum_repetitions,
        3
    )

    expect_equal(
        result$identifier$unique_rate,
        0.5
    )

    expect_false(result$identifier$fully_unique)

    expect_false(result$identifier$raw_identifiers_retained)

})


test_that("Identifier profiles do not retain raw identifiers", {

    result = .anon_profile_identifier(

        c(
            "SECRET-ID-123",
            "SECRET-ID-456"
        )
    )

    output = paste(

        capture.output(str(result)),

        collapse = "\n"
    )

    expect_false(

        grepl(

            "SECRET-ID-123",

            output,

            fixed = TRUE
        )
    )

    expect_true(
        result$identifier$fully_unique
    )

})


#### 21. Unknown Variable Profiling ####

test_that("Unknown variables retain structural information", {

    result = .anon_profile_unknown(

        rep(NA_real_, 100)
    )

    expect_equal(result$unknown$n, 100)

    expect_equal(result$unknown$n_observed, 0)

    expect_equal(result$unknown$n_missing, 100)

    expect_true(result$unknown$all_missing)

})


#### 22. Individual Variable Profiles ####

test_that("Individual profiles have the expected class", {

    result = .anon_profile_variable(

        x = c(1.2, 2.5, 3.7),

        variable = "height"
    )

    expect_s3_class(

        result,

        "anonymiser_variable_profile"
    )

    expect_identical(
        result$variable,
        "height"
    )

    expect_identical(
        result$type,
        "continuous"
    )

    expect_true(
        result$local_only
    )

    expect_false(
        result$differential_privacy
    )

})


test_that("Potential identifiers receive protected profiles", {

    result = .anon_profile_variable(

        x = 1:100,

        variable = "id"
    )

    expect_identical(
        result$profiled_as,
        "identifier"
    )

    expect_true(
        result$potential_identifier
    )

    expect_null(
        result$profile$numeric
    )

    expect_true(

        is.list(
            result$profile$identifier
        )
    )

})


test_that("Manual statistical overrides are respected", {

    x = rep(18:30, 10)

    classification = .anon_detect_type(

        x = x,

        variable = "age",

        override = "continuous"
    )

    result = .anon_profile_variable(

        x = x,

        variable = "age",

        classification = classification
    )

    expect_identical(
        result$type,
        "continuous"
    )

    expect_identical(
        result$source,
        "manual"
    )

})


test_that("Potential identifier protection overrides detailed profiling", {

    x = paste0(
        "SECRET-ID-",
        1:100
    )

    classification = .anon_detect_type(

        x = x,

        variable = "customer_id",

        override = "nominal"
    )

    result = .anon_profile_variable(

        x = x,

        variable = "customer_id",

        classification = classification
    )

    expect_identical(
        result$type,
        "nominal"
    )

    expect_identical(
        result$profiled_as,
        "identifier"
    )

    expect_null(
        result$profile$categorical
    )

})


#### 23. Complete Dataset Profiling ####

test_that("Dataset profiles contain the expected class and components", {

    result = .anon_profile_data(

        profiling_test_data()
    )

    expect_s3_class(

        result,

        "anonymiser_profile"
    )

    expect_identical(

        names(result),

        c(
            "profiles",
            "table",
            "summary",
            "configuration",
            "metadata"
        )
    )

    expect_equal(
        result$summary$total,
        8
    )

    expect_equal(
        nrow(result$table),
        8
    )

})


test_that("Dataset profiles preserve variable names and ordering", {

    data = profiling_test_data()

    result = .anon_profile_data(data)

    expect_identical(

        names(result$profiles),

        names(data)
    )

    expect_identical(

        result$table$variable,

        names(data)
    )

})


test_that("Dataset profiling supports existing classifications", {

    data = profiling_test_data()

    classification = .anon_detect_types(data)

    result = .anon_profile_data(

        data = data,

        classification = classification
    )

    expect_identical(

        result$table$type,

        classification$types$type
    )

})


test_that("Dataset profiling accepts manual type specifications", {

    result = .anon_profile_data(

        data = profiling_test_data(),

        types = list(

            age = "continuous"
        )
    )

    expect_identical(

        result$profiles$age$type,

        "continuous"
    )

    expect_identical(

        result$profiles$age$source,

        "manual"
    )

})


test_that("Inconsistent dataset classifications are rejected", {

    data = profiling_test_data()

    classification = .anon_detect_types(

        data.frame(x = 1:10)
    )

    expect_error(

        .anon_profile_data(

            data = data,

            classification = classification
        ),

        "ANON-M407"
    )

})


test_that("Competing classification specifications are rejected", {

    data = profiling_test_data()

    classification = .anon_detect_types(data)

    expect_error(

        .anon_profile_data(

            data = data,

            types = list(age = "continuous"),

            classification = classification
        ),

        "ANON-M407"
    )

})


test_that("Dataset profiles retain local-only metadata", {

    result = .anon_profile_data(

        profiling_test_data()
    )

    expect_true(
        result$metadata$local_only
    )

    expect_false(
        result$metadata$differential_privacy
    )

    expect_false(
        result$metadata$export_eligible
    )

    expect_identical(
        result$metadata$status,
        "profiled"
    )

})


#### 24. Profiling Input Integrity ####

test_that("Profiling does not modify original data", {

    data = profiling_test_data()

    original = data

    result = .anon_profile_data(data)

    expect_identical(

        data,

        original
    )

})


test_that("Profiling does not alter the random seed", {

    set.seed(123)

    original_seed = .Random.seed

    result = .anon_profile_data(

        profiling_test_data()
    )

    expect_identical(

        .Random.seed,

        original_seed
    )

})


test_that("Dataset profiles do not retain original data frames", {

    result = .anon_profile_data(

        profiling_test_data()
    )

    expect_false(

        "data" %in% names(result)
    )

    expect_false(

        "original_data" %in% names(result)
    )

    expect_false(

        "original_data" %in% names(result$metadata)
    )

})


test_that("Profiling supports non-standard variable names", {

    data = data.frame(

        "Annual Income" = c(
            1.2, 2.5, 3.7
        ),

        check.names = FALSE
    )

    result = .anon_profile_data(data)

    expect_identical(

        names(result$profiles),

        "Annual Income"
    )

    expect_identical(

        result$table$variable,

        "Annual Income"
    )

})