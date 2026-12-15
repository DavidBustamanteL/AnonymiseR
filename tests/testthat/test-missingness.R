#### 1. Test Data ####

missingness_test_data = function() {

    data.frame(
        age = c(
            20, 25, 30, 35,
            40, 45, 50, 55
        ),
        income = c(
            100, NA, 200, NA,
            300, NA, 400, NA
        ),
        education = factor(
            c(
                "Low", NA, "High", NA,
                "Low", "High", "High", NA
            ),
            levels = c("Low", "High")
        ),
        employed = c(
            TRUE, FALSE, TRUE, FALSE,
            TRUE, FALSE, TRUE, FALSE
        )
    )
}


#### 2. Missingness Configuration ####

test_that("Default missingness configuration is correct", {

    result = .anon_missingness_config()

    expect_identical(result$rare_count, 5L)

    expect_equal(result$rare_probability, 0.01)

    expect_identical(result$max_patterns, 1000L)

    expect_identical(result$max_categories, 50L)

    expect_identical(result$numeric_bins, 5L)

    expect_equal(result$dependence_threshold, 0.30)

    expect_false(result$infinite_as_missing)

})


test_that("Missingness configuration is customisable", {

    result = .anon_missingness_config(
        rare_count = 2,
        rare_probability = 0.05,
        max_patterns = 10,
        max_categories = 20,
        numeric_bins = 4,
        dependence_threshold = 0.5,
        infinite_as_missing = TRUE
    )

    expect_identical(result$rare_count, 2L)

    expect_equal(result$rare_probability, 0.05)

    expect_identical(result$max_patterns, 10L)

    expect_identical(result$max_categories, 20L)

    expect_identical(result$numeric_bins, 4L)

    expect_equal(result$dependence_threshold, 0.5)

    expect_true(result$infinite_as_missing)

})


test_that("Invalid missingness configurations are rejected", {

    expect_error(
        .anon_missingness_config(rare_count = 0),
        "ANON-S314"
    )

    expect_error(
        .anon_missingness_config(rare_probability = 2),
        "ANON-S315"
    )

    expect_error(
        .anon_missingness_config(max_patterns = 0),
        "ANON-S314"
    )

    expect_error(
        .anon_missingness_config(max_categories = 1),
        "ANON-S314"
    )

    expect_error(
        .anon_missingness_config(numeric_bins = 1),
        "ANON-S314"
    )

    expect_error(
        .anon_missingness_config(dependence_threshold = -1),
        "ANON-S315"
    )

    expect_error(
        .anon_missingness_config(
            infinite_as_missing = "TRUE"
        ),
        "ANON-S313"
    )

})


#### 3. Special Numerical Values ####

test_that("Infinite observations are identified separately", {

    x = c(
        1, NA, NaN, Inf, -Inf, 2
    )

    expect_identical(
        .anon_missingness_infinite(x),
        c(FALSE, FALSE, FALSE, TRUE, TRUE, FALSE)
    )

})


test_that("NaN observations are identified separately", {

    x = c(
        1, NA, NaN, Inf, -Inf, 2
    )

    expect_identical(
        .anon_missingness_nan(x),
        c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE)
    )

})


test_that("Character variables do not contain numerical special values", {

    x = c(
        "Inf", "NaN", NA_character_
    )

    expect_identical(
        .anon_missingness_infinite(x),
        rep(FALSE, 3)
    )

    expect_identical(
        .anon_missingness_nan(x),
        rep(FALSE, 3)
    )

})


#### 4. Missingness Indicators ####

test_that("NA and NaN are missing by default", {

    x = c(
        1, NA, NaN, Inf, -Inf, 2
    )

    expect_identical(
        .anon_missingness_indicator(x),
        c(FALSE, TRUE, TRUE, FALSE, FALSE, FALSE)
    )

})


test_that("Infinite observations can optionally be treated as missing", {

    x = c(
        1, NA, NaN, Inf, -Inf, 2
    )

    expect_identical(
        .anon_missingness_indicator(
            x,
            infinite_as_missing = TRUE
        ),
        c(FALSE, TRUE, TRUE, TRUE, TRUE, FALSE)
    )

})


test_that("Categorical missingness indicators are correct", {

    x = factor(
        c("A", NA, "B")
    )

    expect_identical(
        .anon_missingness_indicator(x),
        c(FALSE, TRUE, FALSE)
    )

})


test_that("Temporal missingness indicators are correct", {

    x = as.Date(
        c("2020-01-01", NA)
    )

    expect_identical(
        .anon_missingness_indicator(x),
        c(FALSE, TRUE)
    )

})


#### 5. Missingness Matrices ####

test_that("Missingness matrices have correct dimensions", {

    data = missingness_test_data()

    result = .anon_missingness_matrix(data)

    expect_true(is.matrix(result))

    expect_true(is.logical(result))

    expect_equal(dim(result), c(8, 4))

    expect_identical(colnames(result), names(data))

    expect_null(rownames(result))

})


test_that("Missingness matrices match base R missingness", {

    data = missingness_test_data()

    result = .anon_missingness_matrix(data)

    expected = is.na(data)

    rownames(expected) = NULL

    expect_identical(result, expected)

})


test_that("Single-variable missingness matrices are supported", {

    data = data.frame(
        x = c(1, NA, 3)
    )

    result = .anon_missingness_matrix(data)

    expect_equal(dim(result), c(3, 1))

    expect_identical(
        as.vector(result),
        c(FALSE, TRUE, FALSE)
    )

})


test_that("Invalid missingness matrices are rejected", {

    invalid = list(
        NULL,
        c(TRUE, FALSE),
        matrix(1:4, nrow = 2),
        matrix(c(TRUE, NA), ncol = 1),
        matrix(TRUE, nrow = 0, ncol = 1),
        matrix(TRUE, nrow = 2, ncol = 0),
        matrix(TRUE, nrow = 2, ncol = 2)
    )

    for (value in invalid) {

        expect_error(
            .anon_validate_missingness_matrix(value),
            "ANON-M413"
        )

    }

})


test_that("Valid missingness matrices pass validation", {

    result = .anon_missingness_matrix(
        missingness_test_data()
    )

    expect_true(
        .anon_validate_missingness_matrix(result)
    )

})


#### 6. Variable-Level Missingness ####

test_that("Variable-level missingness counts are correct", {

    result =
        .anon_missingness_variable_profile(
            missingness_test_data()
        )

    expect_identical(
        result$variable,
        c("age", "income", "education", "employed")
    )

    expect_equal(
        result$n_missing,
        c(0, 4, 3, 0)
    )

    expect_equal(
        result$n_observed,
        c(8, 4, 5, 8)
    )

    expect_equal(
        result$missing_rate,
        c(0, 0.5, 0.375, 0)
    )

    expect_equal(
        result$observed_rate,
        c(1, 0.5, 0.625, 1)
    )

    expect_identical(
        result$complete,
        c(TRUE, FALSE, FALSE, TRUE)
    )

    expect_false(any(result$all_missing))

    expect_identical(
        result$partially_missing,
        c(FALSE, TRUE, TRUE, FALSE)
    )

})


test_that("NA NaN and infinity counts are separated", {

    data = data.frame(
        x = c(1, NA, NaN, Inf, -Inf)
    )

    result =
        .anon_missingness_variable_profile(data)

    expect_equal(result$n_missing, 2)

    expect_equal(result$n_na, 1)

    expect_equal(result$n_nan, 1)

    expect_equal(result$n_infinite, 2)

    expect_equal(result$n_observed, 3)

})


test_that("Infinite-as-missing configuration changes missing counts", {

    data = data.frame(
        x = c(1, NA, NaN, Inf, -Inf)
    )

    config = .anon_missingness_config(
        infinite_as_missing = TRUE
    )

    result =
        .anon_missingness_variable_profile(
            data = data,
            config = config
        )

    expect_equal(result$n_missing, 4)

    expect_equal(result$n_observed, 1)

    expect_equal(result$n_nan, 1)

    expect_equal(result$n_infinite, 2)

})


test_that("Entirely missing variables are identified", {

    data = data.frame(
        x = rep(NA_real_, 10),
        y = 1:10
    )

    result =
        .anon_missingness_variable_profile(data)

    expect_identical(
        result$all_missing,
        c(TRUE, FALSE)
    )

    expect_identical(
        result$complete,
        c(FALSE, TRUE)
    )

    expect_false(
        any(result$partially_missing)
    )

})


test_that("Inconsistent datasets and matrices are rejected", {

    data = missingness_test_data()

    matrix = .anon_missingness_matrix(data)

    expect_error(
        .anon_missingness_variable_profile(
            data = data[-1, ],
            matrix = matrix
        ),
        "ANON-M414"
    )

    expect_error(
        .anon_missingness_variable_profile(
            data = data[, rev(names(data))],
            matrix = matrix
        ),
        "ANON-M414"
    )

})


#### 7. Observation-Level Missingness ####

test_that("Observation-level completeness is correctly calculated", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    result =
        .anon_missingness_observation_profile(matrix)

    expect_equal(result$n, 8)

    expect_equal(result$p, 4)

    expect_equal(result$complete_observations, 4)

    expect_equal(result$incomplete_observations, 4)

    expect_equal(result$entirely_missing_observations, 0)

    expect_equal(result$partially_missing_observations, 4)

    expect_equal(result$complete_rate, 0.5)

    expect_equal(result$incomplete_rate, 0.5)

    expect_equal(result$mean_missing_cells, 7 / 8)

    expect_equal(result$maximum_missing_cells, 2)

})


test_that("Observation missingness distributions are correct", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    result =
        .anon_missingness_observation_profile(matrix)

    expect_equal(
        result$distribution$n_missing,
        0:4
    )

    expect_equal(
        result$distribution$n_observations,
        c(4, 1, 3, 0, 0)
    )

    expect_equal(
        sum(result$distribution$probability),
        1
    )

})


test_that("Entirely missing observations are identified", {

    data = data.frame(
        x = c(1, NA, NA),
        y = c(2, NA, 3)
    )

    matrix = .anon_missingness_matrix(data)

    result =
        .anon_missingness_observation_profile(matrix)

    expect_equal(result$complete_observations, 1)

    expect_equal(result$entirely_missing_observations, 1)

    expect_equal(result$partially_missing_observations, 1)

})


#### 8. Missingness Pattern Encoding ####

test_that("Missingness patterns are encoded correctly", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    result = .anon_missingness_patterns(matrix)

    expect_identical(
        result,
        c(
            "0000",
            "0110",
            "0000",
            "0110",
            "0000",
            "0100",
            "0000",
            "0110"
        )
    )

})


test_that("Missingness pattern decoding preserves variable names", {

    result =
        .anon_decode_missingness_pattern(
            pattern = "010",
            variables = c("a", "b", "c")
        )

    expect_identical(
        result,
        c(a = FALSE, b = TRUE, c = FALSE)
    )

})


test_that("Invalid missingness patterns are rejected", {

    invalid = list(
        "",
        "012",
        "01",
        NA_character_,
        101,
        c("010", "101")
    )

    for (value in invalid) {

        expect_error(
            .anon_decode_missingness_pattern(
                pattern = value,
                variables = c("a", "b", "c")
            ),
            "ANON-M415"
        )

    }

})


#### 9. Joint Missingness Pattern Frequencies ####

test_that("Joint missingness pattern frequencies are correct", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    result =
        .anon_missingness_pattern_frequencies(matrix)

    expect_equal(
        result$summary$total_patterns,
        3
    )

    expect_identical(
        result$frequencies$pattern,
        c("0000", "0110", "0100")
    )

    expect_equal(
        result$frequencies$count,
        c(4, 3, 1)
    )

    expect_equal(
        result$frequencies$probability,
        c(0.5, 0.375, 0.125)
    )

    expect_equal(
        result$frequencies$n_missing,
        c(0, 2, 1)
    )

    expect_true(
        result$summary$complete_pattern_present
    )

    expect_false(
        result$summary$entirely_missing_pattern_present
    )

    expect_false(result$truncated)

})


test_that("Rare missingness patterns are correctly identified", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    config = .anon_missingness_config(
        rare_count = 2,
        rare_probability = 0
    )

    result =
        .anon_missingness_pattern_frequencies(
            matrix = matrix,
            config = config
        )

    expect_equal(result$summary$rare_patterns, 1)

    expect_equal(result$summary$rare_observations, 1)

    expect_equal(result$summary$rare_probability, 0.125)

    expect_equal(result$summary$singleton_patterns, 1)

    expect_identical(
        result$frequencies$rare,
        c(FALSE, FALSE, TRUE)
    )

})


test_that("Pattern retention limits preserve full aggregate information", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    config = .anon_missingness_config(
        max_patterns = 2
    )

    result =
        .anon_missingness_pattern_frequencies(
            matrix = matrix,
            config = config
        )

    expect_true(result$truncated)

    expect_equal(nrow(result$frequencies), 2)

    expect_equal(result$summary$total_patterns, 3)

    expect_equal(result$summary$retained_patterns, 2)

    expect_equal(result$summary$omitted_patterns, 1)

    expect_equal(result$summary$retained_probability, 0.875)

    expect_equal(result$summary$omitted_probability, 0.125)

})


test_that("Pattern concentration uses all observed patterns", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    full = .anon_missingness_pattern_frequencies(
        matrix
    )

    limited = .anon_missingness_pattern_frequencies(
        matrix = matrix,
        config = .anon_missingness_config(
            max_patterns = 1
        )
    )

    expect_equal(
        limited$summary$entropy,
        full$summary$entropy
    )

    expect_equal(
        limited$summary$hhi,
        full$summary$hhi
    )

})


#### 10. Joint Missingness Counts ####

test_that("Joint missingness counts are correctly calculated", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    result = .anon_missingness_joint_counts(
        matrix
    )

    expect_equal(result["income", "education"], 3)

    expect_equal(result["education", "income"], 3)

    expect_equal(result["income", "income"], 4)

    expect_equal(result["education", "education"], 3)

    expect_equal(result["age", "income"], 0)

    expect_equal(result, t(result))

})


test_that("Joint missingness probabilities are correctly calculated", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    result =
        .anon_missingness_joint_probabilities(
            matrix
        )

    expect_equal(
        result["income", "education"],
        3 / 8
    )

    expect_equal(
        result["income", "income"],
        4 / 8
    )

    expect_equal(
        result["education", "education"],
        3 / 8
    )

})


test_that("Joint observed probabilities are correct", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    result =
        .anon_missingness_joint_observed(matrix)

    expect_equal(
        result["income", "education"],
        4 / 8
    )

    expect_equal(
        result["age", "age"],
        1
    )

    expect_equal(
        result["income", "income"],
        0.5
    )

})


#### 11. Conditional Missingness Probabilities ####

test_that("Conditional missingness probabilities preserve direction", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    result =
        .anon_missingness_conditional_probabilities(
            matrix
        )

    expect_equal(
        result["income", "education"],
        1
    )

    expect_equal(
        result["education", "income"],
        0.75
    )

    expect_equal(
        result["age", "income"],
        0
    )

    expect_equal(
        result["income", "income"],
        1
    )

})


test_that("Zero conditioning probabilities produce undefined values", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    result =
        .anon_missingness_conditional_probabilities(
            matrix
        )

    expect_true(
        all(is.na(result[, "age"]))
    )

    expect_true(
        all(is.na(result[, "employed"]))
    )

})


test_that("Missingness conditional on observed values is correct", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    result =
        .anon_missingness_given_observed(matrix)

    expect_equal(
        result["income", "education"],
        1 / 5
    )

    expect_equal(
        result["education", "income"],
        0
    )

    expect_equal(
        result["income", "age"],
        0.5
    )

    expect_equal(
        result["income", "income"],
        0
    )

})


test_that("Entirely missing conditioning variables have undefined observed-condition probabilities", {

    data = data.frame(
        x = rep(NA_real_, 5),
        y = c(1, NA, 2, NA, 3)
    )

    matrix = .anon_missingness_matrix(data)

    result =
        .anon_missingness_given_observed(matrix)

    expect_true(
        all(is.na(result[, "x"]))
    )

})


#### 12. Phi Correlations ####

test_that("Phi correlations agree with Pearson correlations", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    result =
        .anon_missingness_correlations(matrix)

    expected = stats::cor(
        as.numeric(matrix[, "income"]),
        as.numeric(matrix[, "education"])
    )

    expect_equal(
        result["income", "education"],
        expected
    )

    expect_equal(
        result["income", "income"],
        1
    )

    expect_equal(
        result["education", "education"],
        1
    )

})


test_that("Constant missingness indicators have undefined correlations", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    result =
        .anon_missingness_correlations(matrix)

    expect_true(
        all(is.na(result["age", ]))
    )

    expect_true(
        all(is.na(result[, "employed"]))
    )

})


test_that("Identical missingness indicators have perfect positive dependence", {

    data = data.frame(
        x = c(1, NA, 2, NA),
        y = c(5, NA, 6, NA)
    )

    result =
        .anon_missingness_correlations(
            .anon_missingness_matrix(data)
        )

    expect_equal(result["x", "y"], 1)

})


test_that("Complementary missingness indicators have perfect negative dependence", {

    data = data.frame(
        x = c(1, NA, 2, NA),
        y = c(NA, 5, NA, 6)
    )

    result =
        .anon_missingness_correlations(
            .anon_missingness_matrix(data)
        )

    expect_equal(result["x", "y"], -1)

})


test_that("Empirically independent missingness indicators have zero correlation", {

    data = data.frame(
        x = c(1, 1, NA, NA),
        y = c(1, NA, 1, NA)
    )

    result =
        .anon_missingness_correlations(
            .anon_missingness_matrix(data)
        )

    expect_equal(result["x", "y"], 0)

})


test_that("Single-observation correlations are undefined", {

    data = data.frame(
        x = 1,
        y = NA_real_
    )

    result =
        .anon_missingness_correlations(
            .anon_missingness_matrix(data)
        )

    expect_true(all(is.na(result)))

})


#### 13. Independence Reference ####

test_that("Joint independence reference probabilities are correct", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    result =
        .anon_missingness_independence(matrix)

    expect_equal(
        result["income", "education"],
        0.5 * 0.375
    )

    expect_equal(
        result["age", "income"],
        0
    )

})


test_that("Excess joint missingness probabilities are correctly calculated", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    result =
        .anon_missingness_excess_joint(matrix)

    expect_equal(
        result["income", "education"],
        0.375 - 0.5 * 0.375
    )

})


#### 14. Pairwise Missingness Profiles ####

test_that("Pairwise missingness profiles contain every distinct variable pair", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    result = .anon_missingness_pairwise(matrix)

    expect_equal(
        nrow(result$table),
        choose(4, 2)
    )

    expect_equal(
        dim(result$joint_counts),
        c(4, 4)
    )

    expect_equal(
        dim(result$correlations),
        c(4, 4)
    )

})


test_that("Pairwise contingency counts are correct", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    result = .anon_missingness_pairwise(matrix)

    row = result$table[
        result$table$variable_1 == "income" &
            result$table$variable_2 == "education",
        ,
        drop = FALSE
    ]

    expect_equal(row$both_missing, 3)

    expect_equal(row$only_first_missing, 1)

    expect_equal(row$only_second_missing, 0)

    expect_equal(row$both_observed, 4)

    expect_equal(
        row$both_missing +
            row$only_first_missing +
            row$only_second_missing +
            row$both_observed,
        8
    )

})


test_that("Single-variable datasets have empty pairwise tables", {

    data = data.frame(
        x = c(1, NA, 3)
    )

    result = .anon_missingness_pairwise(
        .anon_missingness_matrix(data)
    )

    expect_equal(nrow(result$table), 0)

    expect_equal(ncol(result$table), 14)

    expect_equal(dim(result$joint_counts), c(1, 1))

})


#### 15. Structural Missingness ####

test_that("Identical missingness is correctly identified", {

    data = data.frame(
        x = c(1, NA, 2, NA),
        y = c(5, NA, 6, NA)
    )

    pairwise = .anon_missingness_pairwise(
        .anon_missingness_matrix(data)
    )

    result =
        .anon_missingness_structural(pairwise)

    expect_identical(
        result$relationship,
        "identical_missingness"
    )

    expect_equal(
        result$supporting_observations,
        4
    )

})


test_that("Directional missingness implications are correctly identified", {

    data = data.frame(
        x = c(1, NA, 2, NA),
        y = c(NA, NA, 3, NA)
    )

    pairwise = .anon_missingness_pairwise(
        .anon_missingness_matrix(data)
    )

    result =
        .anon_missingness_structural(pairwise)

    expect_true(
        "first_missing_implies_second_missing" %in%
            result$relationship
    )

    expect_false(
        "second_missing_implies_first_missing" %in%
            result$relationship
    )

})


test_that("Mutually exclusive missingness is identified", {

    data = data.frame(
        x = c(NA, 1, 2, 3),
        y = c(1, NA, 2, 3)
    )

    pairwise = .anon_missingness_pairwise(
        .anon_missingness_matrix(data)
    )

    result =
        .anon_missingness_structural(pairwise)

    expect_true(
        "mutually_exclusive_missingness" %in%
            result$relationship
    )

})


test_that("Complementary missingness also implies mutually exclusive observation", {

    data = data.frame(
        x = c(1, NA, 2, NA),
        y = c(NA, 5, NA, 6)
    )

    pairwise = .anon_missingness_pairwise(
        .anon_missingness_matrix(data)
    )

    result =
        .anon_missingness_structural(pairwise)

    expect_true(
        "mutually_exclusive_missingness" %in%
            result$relationship
    )

    expect_true(
        "mutually_exclusive_observation" %in%
            result$relationship
    )

})


test_that("Trivial relationships involving constant indicators are excluded", {

    data = data.frame(
        x = 1:10,
        y = rep(NA_real_, 10),
        z = rep(c(1, NA), 5)
    )

    pairwise = .anon_missingness_pairwise(
        .anon_missingness_matrix(data)
    )

    result =
        .anon_missingness_structural(pairwise)

    expect_equal(nrow(result), 0)

})


#### 16. Conditional Numerical Grouping ####

test_that("Numerical predictors are grouped using empirical quantiles", {

    config = .anon_missingness_config(
        numeric_bins = 5
    )

    result =
        .anon_missingness_numeric_groups(
            x = 1:100,
            config = config
        )

    expect_identical(
        result$grouping,
        "quantile_groups"
    )

    expect_equal(result$n_groups, 5)

    expect_length(result$groups, 100)

    expect_equal(
        as.integer(table(result$groups)),
        rep(20, 5)
    )

})


test_that("Numerical grouping excludes nonfinite predictors", {

    result =
        .anon_missingness_numeric_groups(
            c(1, 2, 3, NA, NaN, Inf, -Inf)
        )

    expect_true(
        all(is.na(result$groups[4:7]))
    )

    expect_false(
        anyNA(result$groups[1:3])
    )

})


test_that("Constant numerical predictors form a single group", {

    result =
        .anon_missingness_numeric_groups(
            rep(10, 100)
        )

    expect_identical(
        result$grouping,
        "constant_numeric"
    )

    expect_equal(result$n_groups, 1)

    expect_true(
        all(result$groups == "Group 1")
    )

})


test_that("All-missing numerical predictors cannot form groups", {

    result =
        .anon_missingness_numeric_groups(
            rep(NA_real_, 10)
        )

    expect_identical(
        result$grouping,
        "unavailable"
    )

    expect_equal(result$n_groups, 0)

    expect_true(all(is.na(result$groups)))

})


test_that("Repeated numerical quantiles do not create invalid intervals", {

    result =
        .anon_missingness_numeric_groups(
            c(rep(0, 90), rep(1, 10))
        )

    expect_true(
        result$n_groups >= 1
    )

    expect_false(anyNA(result$groups))

})


#### 17. Conditional Categorical Grouping ####

test_that("Categorical grouping preserves observed labels", {

    x = factor(
        c("A", "B", NA, "A")
    )

    result =
        .anon_missingness_categorical_groups(x)

    expect_identical(
        result$groups,
        c("A", "B", NA_character_, "A")
    )

    expect_identical(
        result$grouping,
        "categorical"
    )

    expect_equal(result$n_groups, 2)

})


test_that("High-cardinality conditioning variables are restricted", {

    result =
        .anon_missingness_categorical_groups(
            x = paste0("Category-", 1:100),
            config = .anon_missingness_config(
                max_categories = 10
            )
        )

    expect_null(result$groups)

    expect_identical(
        result$grouping,
        "high_cardinality"
    )

    expect_equal(result$n_groups, 100)

})


#### 18. Conditional Missingness Profiles ####

test_that("Conditional missingness identifies employment-related missingness", {

    data = missingness_test_data()

    result = .anon_missingness_conditional(
        data = data,
        target = "income",
        predictor = "employed"
    )

    expect_s3_class(
        result,
        "anonymiser_conditional_missingness"
    )

    expect_equal(nrow(result$table), 2)

    expect_equal(
        result$table$missing_rate[
            result$table$group == "TRUE"
        ],
        0
    )

    expect_equal(
        result$table$missing_rate[
            result$table$group == "FALSE"
        ],
        1
    )

    expect_equal(
        result$summary$overall_target_missing_rate,
        0.5
    )

    expect_equal(
        result$summary$maximum_absolute_difference,
        0.5
    )

    expect_equal(
        result$summary$missing_rate_range,
        1
    )

    expect_equal(
        result$summary$n_conditioned,
        8
    )

})


test_that("Missing conditioning observations are excluded", {

    data = missingness_test_data()

    result = .anon_missingness_conditional(
        data = data,
        target = "income",
        predictor = "education"
    )

    expect_equal(
        result$summary$n_conditioned,
        5
    )

    expect_equal(
        result$summary$n_excluded,
        3
    )

    expect_equal(
        sum(result$table$n),
        5
    )

    expect_equal(
        sum(result$table$n_missing),
        1
    )

})


test_that("Numerical conditional profiles use groups rather than raw values", {

    data = data.frame(
        measurement = seq(
            10.1, 20.1,
            length.out = 100
        ),
        income = c(
            rep(NA_real_, 50),
            rep(100, 50)
        )
    )

    result = .anon_missingness_conditional(
        data = data,
        target = "income",
        predictor = "measurement",
        types = list(
            measurement = "continuous"
        )
    )

    expect_identical(
        result$grouping,
        "quantile_groups"
    )

    expect_equal(
        result$summary$n_groups,
        5
    )

    expect_equal(
        sum(result$table$n),
        100
    )

    expect_equal(
        sum(result$table$n_missing),
        50
    )

    expect_true(
        all(grepl("^Group ", result$table$group))
    )

})


test_that("Protected identifiers are not used as conditioning groups", {

    data = data.frame(
        id = 1:100,
        income = rep(c(1, NA), 50)
    )

    result = .anon_missingness_conditional(
        data = data,
        target = "income",
        predictor = "id"
    )

    expect_identical(
        result$metadata$status,
        "not_available"
    )

    expect_equal(nrow(result$table), 0)

    expect_equal(result$summary$n_conditioned, 0)

    expect_false(result$metadata$export_eligible)

})


test_that("Free-text predictors are excluded from conditioning", {

    data = data.frame(
        comments = rep(
            "Private artificial text.",
            20
        ),
        income = rep(c(1, NA), 10)
    )

    result = .anon_missingness_conditional(
        data = data,
        target = "income",
        predictor = "comments",
        types = list(
            comments = "text"
        )
    )

    expect_identical(
        result$grouping,
        "protected_or_unsupported"
    )

    expect_equal(nrow(result$table), 0)

})


test_that("Invalid conditional variable selections are rejected", {

    data = missingness_test_data()

    expect_error(
        .anon_missingness_conditional(
            data = data,
            target = "income",
            predictor = "income"
        ),
        "ANON-M416"
    )

    expect_error(
        .anon_missingness_conditional(
            data = data,
            target = c("income", "age"),
            predictor = "employed"
        ),
        "ANON-M416"
    )

    expect_error(
        .anon_missingness_conditional(
            data = data,
            target = "invalid",
            predictor = "employed"
        ),
        "ANON-S318"
    )

})


test_that("Conditional profiles do not identify missingness mechanisms", {

    result = .anon_missingness_conditional(
        data = missingness_test_data(),
        target = "income",
        predictor = "employed"
    )

    expect_false(
        result$metadata$mechanism_identified
    )

    expect_false(
        result$metadata$differential_privacy
    )

    expect_true(
        result$metadata$local_only
    )

    expect_false(
        result$metadata$export_eligible
    )

})


#### 19. Missingness Dependence Diagnostics ####

test_that("Dependent missingness pairs are correctly identified", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    pairwise = .anon_missingness_pairwise(matrix)

    result =
        .anon_missingness_diagnostics(pairwise)

    expect_equal(result$summary$total_pairs, 6)

    expect_equal(result$summary$defined_correlations, 1)

    expect_equal(result$summary$undefined_correlations, 5)

    expect_equal(result$summary$dependent_pairs, 1)

    expect_equal(result$summary$positive_dependence, 1)

    expect_equal(result$summary$negative_dependence, 0)

    expect_equal(nrow(result$table), 1)

})


test_that("Dependence thresholds are configurable", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    pairwise = .anon_missingness_pairwise(matrix)

    result =
        .anon_missingness_diagnostics(
            pairwise = pairwise,
            config = .anon_missingness_config(
                dependence_threshold = 0.9
            )
        )

    expect_equal(result$summary$dependent_pairs, 0)

    expect_equal(nrow(result$table), 0)

})


test_that("Negative missingness dependence is recognised", {

    data = data.frame(
        x = c(1, NA, 2, NA),
        y = c(NA, 5, NA, 6)
    )

    result =
        .anon_missingness_diagnostics(
            .anon_missingness_pairwise(
                .anon_missingness_matrix(data)
            )
        )

    expect_equal(result$summary$negative_dependence, 1)

    expect_equal(result$summary$maximum_absolute_correlation, 1)

})


test_that("Dependence diagnostics do not imply formal independence tests", {

    matrix = .anon_missingness_matrix(
        missingness_test_data()
    )

    result =
        .anon_missingness_diagnostics(
            .anon_missingness_pairwise(matrix)
        )

    expect_false(
        result$summary$formal_independence_test_performed
    )

    expect_false(
        result$summary$mechanism_identified
    )

})


#### 20. Complete Missingness Profiles ####

test_that("Dataset missingness profiles have the expected S3 class", {

    result = .anon_profile_missingness(
        missingness_test_data()
    )

    expect_s3_class(
        result,
        "anonymiser_missingness_profile"
    )

    expect_identical(
        names(result),
        c(
            "variables",
            "observations",
            "patterns",
            "pairwise",
            "diagnostics",
            "summary",
            "configuration",
            "metadata"
        )
    )

})


test_that("Dataset missingness summaries are correct", {

    result = .anon_profile_missingness(
        missingness_test_data()
    )

    summary = result$summary

    expect_equal(summary$n, 8)

    expect_equal(summary$p, 4)

    expect_equal(summary$total_cells, 32)

    expect_equal(summary$total_missing, 7)

    expect_equal(summary$total_observed, 25)

    expect_equal(summary$missing_rate, 7 / 32)

    expect_equal(summary$observed_rate, 25 / 32)

    expect_equal(summary$variables_with_missingness, 2)

    expect_equal(summary$complete_variables, 2)

    expect_equal(summary$entirely_missing_variables, 0)

    expect_equal(summary$partially_missing_variables, 2)

    expect_equal(summary$complete_observations, 4)

    expect_equal(summary$incomplete_observations, 4)

    expect_equal(summary$total_patterns, 3)

    expect_equal(summary$dependent_pairs, 1)

    expect_identical(summary$mechanism, "undetermined")

})


#### 21. Degenerate Missingness Cases ####

test_that("Complete datasets are correctly profiled", {

    data = data.frame(
        x = 1:10,
        y = rep(c("A", "B"), 5)
    )

    result = .anon_profile_missingness(data)

    expect_equal(result$summary$total_missing, 0)

    expect_equal(result$summary$missing_rate, 0)

    expect_equal(result$summary$complete_variables, 2)

    expect_equal(result$summary$complete_observations, 10)

    expect_equal(result$summary$total_patterns, 1)

    expect_identical(
        result$patterns$frequencies$pattern,
        "00"
    )

    expect_true(
        all(is.na(result$pairwise$correlations))
    )

    expect_equal(
        result$diagnostics$summary$dependent_pairs,
        0
    )

})


test_that("Entirely missing datasets are correctly profiled", {

    data = data.frame(
        x = rep(NA_real_, 10),
        y = rep(NA_character_, 10)
    )

    result = .anon_profile_missingness(data)

    expect_equal(result$summary$total_missing, 20)

    expect_equal(result$summary$missing_rate, 1)

    expect_equal(result$summary$entirely_missing_variables, 2)

    expect_equal(result$summary$entirely_missing_observations, 10)

    expect_equal(result$summary$complete_observations, 0)

    expect_equal(result$summary$total_patterns, 1)

    expect_identical(
        result$patterns$frequencies$pattern,
        "11"
    )

    expect_true(
        all(is.na(result$pairwise$correlations))
    )

})


test_that("Single-variable datasets are correctly profiled", {

    data = data.frame(
        x = c(1, NA, 3)
    )

    result = .anon_profile_missingness(data)

    expect_equal(result$summary$p, 1)

    expect_equal(result$summary$total_missing, 1)

    expect_equal(result$summary$total_patterns, 2)

    expect_equal(nrow(result$pairwise$table), 0)

    expect_equal(nrow(result$diagnostics$structural), 0)

})


test_that("Single-observation datasets are correctly profiled", {

    data = data.frame(
        x = 1,
        y = NA_real_
    )

    result = .anon_profile_missingness(data)

    expect_equal(result$summary$n, 1)

    expect_equal(result$summary$total_missing, 1)

    expect_equal(result$summary$missing_rate, 0.5)

    expect_equal(result$summary$total_patterns, 1)

    expect_true(
        all(is.na(result$pairwise$correlations))
    )

})


#### 22. Special-Value Integration ####

test_that("Dataset profiles preserve special-value diagnostics", {

    data = data.frame(
        x = c(1, NA, NaN, Inf, -Inf),
        y = 1:5
    )

    result = .anon_profile_missingness(data)

    expect_equal(result$summary$n_nan, 1)

    expect_equal(result$summary$n_infinite, 2)

    expect_equal(result$summary$total_missing, 2)

})


test_that("Infinite-as-missing treatment is integrated consistently", {

    data = data.frame(
        x = c(1, NA, NaN, Inf, -Inf),
        y = 1:5
    )

    result = .anon_profile_missingness(
        data = data,
        infinite_as_missing = TRUE
    )

    expect_equal(result$summary$total_missing, 4)

    expect_equal(result$summary$missing_rate, 0.4)

    expect_equal(result$variables$n_missing[1], 4)

    expect_equal(result$observations$incomplete_observations, 4)

    expect_equal(result$pairwise$joint_counts["x", "x"], 4)

    expect_true(result$configuration$infinite_as_missing)

})


#### 23. Missingness Privacy Safeguards ####

test_that("Missingness profiles are explicitly local-only", {

    result = .anon_profile_missingness(
        missingness_test_data()
    )

    expect_true(result$metadata$local_only)

    expect_false(result$metadata$differential_privacy)

    expect_false(result$metadata$export_eligible)

    expect_false(result$metadata$missingness_generated)

})


test_that("Missingness profiles do not retain observation-level matrices", {

    result = .anon_profile_missingness(
        missingness_test_data()
    )

    expect_false(
        result$metadata$indicator_matrix_retained
    )

    expect_false(
        result$metadata$observation_indices_retained
    )

    expect_false(
        "matrix" %in% names(result)
    )

    expect_false(
        "indicators" %in% names(result)
    )

})


test_that("Missingness profiles do not retain original data", {

    result = .anon_profile_missingness(
        missingness_test_data()
    )

    expect_false(
        result$metadata$original_data_retained
    )

    expect_false(
        "data" %in% names(result)
    )

    expect_false(
        "original_data" %in% names(result)
    )

})


test_that("Original identifier values are not retained", {

    data = data.frame(
        id = paste0("PRIVATE-ID-", 1:20),
        income = rep(c(1, NA), 10)
    )

    result = .anon_profile_missingness(data)

    output = paste(
        capture.output(str(result)),
        collapse = "\n"
    )

    expect_false(
        grepl(
            "PRIVATE-ID-",
            output,
            fixed = TRUE
        )
    )

})


#### 24. Input Integrity ####

test_that("Missingness profiling does not modify original data", {

    data = missingness_test_data()

    original = data

    result = .anon_profile_missingness(data)

    expect_identical(data, original)

})


test_that("Missingness profiling does not alter the random seed", {

    set.seed(123)

    original_seed = .Random.seed

    result = .anon_profile_missingness(
        missingness_test_data()
    )

    expect_identical(
        .Random.seed,
        original_seed
    )

})


test_that("Conditional missingness profiling does not alter the random seed", {

    set.seed(123)

    original_seed = .Random.seed

    result = .anon_missingness_conditional(
        data = missingness_test_data(),
        target = "income",
        predictor = "employed"
    )

    expect_identical(
        .Random.seed,
        original_seed
    )

})


test_that("Nonstandard variable names remain supported", {

    data = data.frame(
        "Annual Income" = c(1, NA, 3),
        "Employment Status" = c(TRUE, FALSE, TRUE),
        check.names = FALSE
    )

    result = .anon_profile_missingness(data)

    expect_identical(
        result$variables$variable,
        names(data)
    )

    expect_identical(
        colnames(result$pairwise$correlations),
        names(data)
    )

    expect_identical(
        result$patterns$variables,
        names(data)
    )

})