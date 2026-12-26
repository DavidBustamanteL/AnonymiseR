######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Statistical Utility Configuration ####

test_that("Default statistical utility configuration is valid", {

    config =
        .anon_utility_config()

    expect_equal(

        config$quantiles,

        c(
            0.05,
            0.25,
            0.50,
            0.75,
            0.95
        )
    )

    expect_false(
        config$infinite_as_missing
    )
})


test_that("Custom utility quantiles are supported and ordered", {

    config =
        .anon_utility_config(
            quantiles = c(0.90, 0.10, 0.50),
            infinite_as_missing = TRUE
        )

    expect_equal(
        config$quantiles,
        c(0.10, 0.50, 0.90)
    )

    expect_true(
        config$infinite_as_missing
    )
})


test_that("Invalid utility configurations are rejected", {

    expect_error(
        .anon_utility_config(
            quantiles = c(-0.1, 0.5)
        )
    )

    expect_error(
        .anon_utility_config(
            quantiles = c(0.5, 1.1)
        )
    )

    expect_error(
        .anon_utility_config(
            quantiles = c(0.5, 0.5)
        )
    )

    expect_error(
        .anon_utility_config(
            quantiles = numeric(0)
        )
    )

    expect_error(
        .anon_utility_config(
            quantiles = c(0.5, NA)
        )
    )

    expect_error(
        .anon_utility_config(
            infinite_as_missing = "yes"
        )
    )
})


#### 2. Statistical Utility Example Data ####

###### 2.1. Original Example Data ####

utility_original_data = function() {

    data.frame(

        id =
            seq_len(100),

        age =
            rep(
                c(20L, 30L, 40L, 50L),
                each = 25
            ),

        income =
            rep(
                seq(
                    from = 10000.25,
                    by = 1234.56,
                    length.out = 10
                ),
                each = 10
            ),

        gender =
            factor(
                rep(
                    c("Female", "Male"),
                    each = 50
                )
            ),

        education = ordered(

            rep(
                c("Low", "High"),
                each = 50
            ),

            levels =
                c("Low", "High")
        ),

        employed =
            rep(
                c(TRUE, FALSE),
                each = 50
            )
    )
}


###### 2.2. Synthetic Example Data ####

utility_synthetic_data = function() {

    data =
        utility_original_data()

    data$income =
        data$income + 1000

    data$gender = factor(

        c(
            rep("Female", 60),
            rep("Male", 40)
        ),

        levels =
            c("Female", "Male")
    )

    data
}


#### 3. Statistical Utility Variable Selection ####

test_that("Common variables are selected automatically", {

    original =
        utility_original_data()

    synthetic =
        utility_synthetic_data()

    expect_identical(

        .anon_utility_selection(
            original,
            synthetic
        ),

        names(original)
    )
})


test_that("Explicit utility variable selection is supported", {

    expect_identical(

        .anon_utility_selection(

            original =
                utility_original_data(),

            synthetic =
                utility_synthetic_data(),

            variables =
                c("gender", "age")
        ),

        c(
            "age",
            "gender"
        )
    )
})


test_that("Variables absent from synthetic data cannot be assessed explicitly", {

    original =
        utility_original_data()

    synthetic =
        utility_synthetic_data()

    synthetic$income =
        NULL

    expect_error(

        .anon_utility_selection(
            original = original,
            synthetic = synthetic,
            variables = "income"
        ),

        "income"
    )
})


#### 4. Utility Variable Families ####

test_that("Numerical utility families are correctly detected", {

    expect_identical(
        .anon_utility_numeric_family(1:10),
        "numeric"
    )

    expect_identical(
        .anon_utility_numeric_family(
            as.Date("2026-01-01")
        ),
        "date"
    )

    expect_identical(
        .anon_utility_numeric_family(
            as.POSIXct(
                "2026-01-01",
                tz = "UTC"
            )
        ),
        "datetime"
    )

    expect_identical(
        .anon_utility_numeric_family(
            as.difftime(
                1,
                units = "hours"
            )
        ),
        "duration"
    )

    expect_null(
        .anon_utility_numeric_family(
            factor("A")
        )
    )
})


test_that("Categorical utility families are correctly detected", {

    expect_identical(
        .anon_utility_categorical_family(
            factor("A")
        ),
        "label"
    )

    expect_identical(
        .anon_utility_categorical_family("A"),
        "label"
    )

    expect_identical(
        .anon_utility_categorical_family(TRUE),
        "logical"
    )

    expect_identical(
        .anon_utility_categorical_family(
            c(0, 1)
        ),
        "numeric"
    )
})


#### 5. Numerical and Categorical Value Preparation ####

test_that("Numerical preparation excludes missing and infinite observations", {

    result =

        .anon_utility_numeric_complete(

            c(
                1,
                NA,
                NaN,
                Inf,
                -Inf,
                2
            )
        )

    expect_equal(
        result,
        c(1, 2)
    )
})


test_that("Duration values are converted to consistent units", {

    expect_equal(

        .anon_utility_numeric_values(

            as.difftime(
                c(1, 2),
                units = "hours"
            )
        ),

        c(
            3600,
            7200
        )
    )
})


test_that("Categorical preparation excludes missing values", {

    expect_identical(

        .anon_utility_categorical_complete(
            factor(
                c("A", NA, "B")
            )
        ),

        c(
            "A",
            "B"
        )
    )
})


#### 6. Statistical Difference Measures ####

###### 6.1. Absolute Differences ####

test_that("Absolute differences are correctly calculated", {

    expect_equal(

        .anon_utility_absolute_difference(
            original = c(1, 5),
            synthetic = c(3, 2)
        ),

        c(
            2,
            3
        )
    )
})


###### 6.2. Relative Differences ####

test_that("Relative differences retain their direction", {

    expect_equal(

        .anon_utility_relative_difference(
            original = c(10, -10),
            synthetic = c(12, -12)
        ),

        c(
            0.2,
            -0.2
        )
    )
})


test_that("Relative differences against zero are undefined", {

    expect_true(

        all(

            is.na(

                .anon_utility_relative_difference(
                    original = c(0, 0),
                    synthetic = c(0, 1)
                )
            )
        )
    )
})


###### 6.3. Standardised Mean Differences ####

test_that("Standardised mean differences are correctly calculated", {

    expect_equal(

        .anon_utility_standardised_mean_difference(
            mean_original = 10,
            mean_synthetic = 12,
            sd_original = 2,
            sd_synthetic = 2
        ),

        1
    )

    expect_equal(

        .anon_utility_standardised_mean_difference(
            mean_original = 12,
            mean_synthetic = 10,
            sd_original = 2,
            sd_synthetic = 2
        ),

        -1
    )
})


test_that("Identical constant variables have zero standardised mean differences", {

    expect_equal(

        .anon_utility_standardised_mean_difference(
            mean_original = 10,
            mean_synthetic = 10,
            sd_original = 0,
            sd_synthetic = 0
        ),

        0
    )
})


test_that("Different constants have undefined standardised mean differences", {

    expect_true(

        is.na(

            .anon_utility_standardised_mean_difference(
                mean_original = 10,
                mean_synthetic = 20,
                sd_original = 0,
                sd_synthetic = 0
            )
        )
    )
})


#### 7. Numerical Statistical Utility ####

###### 7.1. Summary Statistics ####

test_that("Numerical summary statistics are correctly calculated", {

    result =

        .anon_utility_numeric_statistics(
            c(1, 2, 3, 4, 5)
        )

    expect_equal(
        result[["mean"]],
        3
    )

    expect_equal(
        result[["median"]],
        3
    )

    expect_equal(
        result[["variance"]],
        2.5
    )

    expect_equal(
        result[["sd"]],
        sqrt(2.5)
    )

    expect_equal(
        result[["minimum"]],
        1
    )

    expect_equal(
        result[["maximum"]],
        5
    )

    expect_equal(
        result[["iqr"]],
        2
    )
})


test_that("All-missing numerical variables produce undefined statistics", {

    result =

        .anon_utility_numeric_statistics(
            rep(NA_real_, 10)
        )

    expect_true(
        all(is.na(result))
    )

    expect_length(
        result,
        7
    )
})


###### 7.2. Quantile Statistics ####

test_that("Numerical quantiles are correctly calculated", {

    result =

        .anon_utility_numeric_quantiles(
            x = 1:5,
            probabilities = c(
                0.25,
                0.50,
                0.75
            )
        )

    expect_equal(
        result,
        c(2, 3, 4)
    )
})


###### 7.3. Numerical Utility Comparisons ####

test_that("Identical numerical distributions have zero statistical differences", {

    result =

        .anon_utility_compare_numeric(
            original = 1:10,
            synthetic = 1:10,
            variable = "income"
        )

    expect_equal(
        nrow(result$statistics),
        12
    )

    expect_true(
        all(
            result$statistics$difference == 0
        )
    )

    expect_equal(
        result$standardised_mean_difference,
        0
    )

    expect_equal(
        result$n_original_valid,
        10
    )

    expect_equal(
        result$n_synthetic_valid,
        10
    )
})


test_that("Numerical utility correctly detects shifted distributions", {

    result =

        .anon_utility_compare_numeric(
            original = 1:10,
            synthetic = 11:20,
            variable = "income"
        )

    mean_row =
        result$statistics$statistic == "mean"

    expect_equal(
        result$statistics$difference[mean_row],
        10
    )

    expect_true(
        result$standardised_mean_difference > 0
    )
})


test_that("Numerical utility supports different sample sizes", {

    result =

        .anon_utility_compare_numeric(
            original = rep(1:10, 100),
            synthetic = rep(1:10, 10),
            variable = "income"
        )

    expect_equal(
        result$n_original_valid,
        1000
    )

    expect_equal(
        result$n_synthetic_valid,
        100
    )

    expect_equal(
        result$standardised_mean_difference,
        0
    )
})


test_that("Incompatible temporal and numerical variables are rejected", {

    expect_error(

        .anon_utility_compare_numeric(
            original =
                as.Date(
                    "2026-01-01"
                ) + 0:4,

            synthetic = 1:5,

            variable = "date"
        ),

        "Incompatible"
    )
})


#### 8. Categorical Statistical Utility ####

test_that("Categorical proportions are correctly calculated", {

    result =

        .anon_utility_compare_categorical(

            original =
                c("A", "A", "B", "B"),

            synthetic =
                c("A", "A", "A", "B"),

            variable =
                "category"
        )

    expect_equal(

        result$statistics$original_proportion,

        c(
            0.50,
            0.50
        )
    )

    expect_equal(

        result$statistics$synthetic_proportion,

        c(
            0.75,
            0.25
        )
    )

    expect_equal(

        result$statistics$proportion_difference,

        c(
            0.25,
            -0.25
        )
    )

    expect_equal(
        result$max_absolute_difference,
        0.25
    )

    expect_equal(
        result$mean_absolute_difference,
        0.25
    )
})


test_that("New and absent synthetic categories are included", {

    result =

        .anon_utility_compare_categorical(

            original =
                c("A", "A", "B"),

            synthetic =
                c("A", "C", "C"),

            variable =
                "category"
        )

    expect_identical(

        result$statistics$category,

        c(
            "A",
            "B",
            "C"
        )
    )

    expect_equal(
        result$statistics$n_original,
        c(2, 1, 0)
    )

    expect_equal(
        result$statistics$n_synthetic,
        c(1, 0, 2)
    )

    expect_equal(
        result$n_shared_categories,
        1
    )
})


test_that("Categorical utility supports all-missing variables safely", {

    result =

        .anon_utility_compare_categorical(

            original =
                c("A", "B"),

            synthetic =
                c(NA_character_, NA_character_),

            variable =
                "category"
        )

    expect_equal(
        result$n_synthetic_valid,
        0
    )

    expect_true(

        all(
            is.na(
                result$statistics$synthetic_proportion
            )
        )
    )

    expect_true(
        is.na(
            result$max_absolute_difference
        )
    )
})


#### 9. Missingness Statistical Utility ####

test_that("Missingness statistics are correctly calculated", {

    result =

        .anon_utility_missingness_statistics(
            c(1, 2, NA, NA)
        )

    expect_equal(
        result$n,
        4
    )

    expect_equal(
        result$n_missing,
        2
    )

    expect_equal(
        result$missing_rate,
        0.50
    )
})


test_that("Infinite and missing values are distinguished", {

    result =

        .anon_utility_missingness_statistics(
            c(1, NA, Inf, -Inf)
        )

    expect_equal(
        result$n_missing,
        1
    )

    expect_equal(
        result$n_nonfinite,
        2
    )

    expect_equal(
        result$n_invalid,
        2
    )
})


test_that("Infinite values may explicitly be treated as missing", {

    result =

        .anon_utility_missingness_statistics(

            x =
                c(1, NA, Inf, -Inf),

            config =
                .anon_utility_config(
                    infinite_as_missing = TRUE
                )
        )

    expect_equal(
        result$n_missing,
        3
    )

    expect_equal(
        result$missing_rate,
        0.75
    )

    expect_equal(
        result$n_invalid,
        0
    )
})


test_that("Missingness utility accommodates unequal sample sizes", {

    result =

        .anon_utility_compare_missingness(

            original =
                c(rep(1, 90), rep(NA, 10)),

            synthetic =
                c(rep(1, 16), rep(NA, 4)),

            variable =
                "income"
        )

    expect_equal(
        result$original_missing_rate,
        0.10
    )

    expect_equal(
        result$synthetic_missing_rate,
        0.20
    )

    expect_equal(
        result$missing_rate_difference,
        0.10
    )

    expect_equal(
        result$absolute_difference,
        0.10
    )
})


#### 10. Individual Variable Utility Assessment ####

test_that("Numerical variable utility is correctly assessed", {

    result =

        .anon_utility_assess_variable(

            original =
                c(1, 2, 3),

            synthetic =
                c(2, 3, 4),

            variable =
                "income",

            details = list(
                type = "continuous",
                potential_identifier = FALSE
            )
        )

    expect_identical(
        result$variable$status,
        "compared"
    )

    expect_identical(
        result$variable$family,
        "numeric"
    )

    expect_equal(
        result$variable$standardised_mean_difference,
        1
    )

    expect_true(
        result$variable$class_preserved
    )

    expect_true(
        result$variable$storage_preserved
    )
})


test_that("Identifier variables are excluded from statistical utility calculations", {

    result =

        .anon_utility_assess_variable(
            original = 1:10,
            synthetic = 11:20,
            variable = "id",

            details = list(
                type = "identifier",
                potential_identifier = TRUE
            )
        )

    expect_identical(
        result$variable$status,
        "identifier_excluded"
    )

    expect_equal(
        nrow(result$numerical),
        0
    )

    expect_equal(
        nrow(result$categorical),
        0
    )

    expect_equal(
        nrow(result$missingness),
        0
    )
})


test_that("Ordinal factor ordering changes are identified", {

    original =
        ordered(
            c("Low", "High"),
            levels = c("Low", "High")
        )

    synthetic =
        ordered(
            c("Low", "High"),
            levels = c("High", "Low")
        )

    result =

        .anon_utility_assess_variable(
            original = original,
            synthetic = synthetic,
            variable = "education",

            details = list(
                type = "ordinal",
                potential_identifier = FALSE
            )
        )

    expect_identical(
        result$variable$status,
        "compared"
    )

    expect_true(
        result$variable$class_preserved
    )

    expect_false(
        result$variable$levels_preserved
    )
})


test_that("Incompatible variable families are recorded without terminating assessment", {

    result =

        .anon_utility_assess_variable(

            original =
                c(1, 2, 3),

            synthetic =
                factor(
                    c("A", "B", "C")
                ),

            variable =
                "income",

            details = list(
                type = "continuous",
                potential_identifier = FALSE
            )
        )

    expect_identical(
        result$variable$status,
        "incompatible"
    )

    expect_false(
        result$variable$class_preserved
    )

    expect_equal(
        nrow(result$numerical),
        0
    )
})


test_that("Insufficient observations are reported explicitly", {

    result =

        .anon_utility_assess_variable(

            original =
                c(1, 2, 3),

            synthetic =
                rep(NA_real_, 3),

            variable =
                "income",

            details = list(
                type = "continuous",
                potential_identifier = FALSE
            )
        )

    expect_identical(
        result$variable$status,
        "insufficient_observations"
    )

    expect_equal(
        result$variable$n_synthetic_valid,
        0
    )
})


#### 11. Statistical Utility Aggregation ####

test_that("Finite means exclude undefined utility differences", {

    expect_equal(

        .anon_utility_finite_mean(
            c(1, 2, NA, Inf)
        ),

        1.5
    )

    expect_true(

        is.na(

            .anon_utility_finite_mean(
                c(NA_real_, Inf)
            )
        )
    )
})


#### 12. Complete Univariate Utility Assessment ####

test_that("Complete utility assessment returns the expected structure", {

    result =

        .anon_assess_univariate_utility(

            original =
                utility_original_data(),

            synthetic =
                utility_synthetic_data()
        )

    expect_s3_class(
        result,
        "anonymiser_univariate_utility"
    )

    expect_true(
        is.data.frame(result$variables)
    )

    expect_true(
        is.data.frame(result$numerical)
    )

    expect_true(
        is.data.frame(result$categorical)
    )

    expect_true(
        is.data.frame(result$missingness)
    )

    expect_true(
        result$assessment$performed
    )

    expect_true(
        result$assessment$univariate_assessed
    )

    expect_false(
        result$assessment$multivariate_assessed
    )

    expect_false(
        result$assessment$analytical_assessed
    )

    expect_equal(
        result$counts$n_original,
        100
    )

    expect_equal(
        result$counts$n_synthetic,
        100
    )
})


test_that("Complete utility assessment excludes identifiers", {

    result =

        .anon_assess_univariate_utility(

            original =
                utility_original_data(),

            synthetic =
                utility_synthetic_data()
        )

    id =
        result$variables$variable == "id"

    expect_identical(

        result$variables$status[id],

        "identifier_excluded"
    )

    expect_false(
        "id" %in% result$numerical$variable
    )

    expect_false(
        "id" %in% result$categorical$variable
    )

    expect_false(
        "id" %in% result$missingness$variable
    )

    expect_true(
        result$summary$n_identifier_excluded >= 1
    )
})


test_that("Selective statistical utility assessment is supported", {

    result =

        .anon_assess_univariate_utility(

            original =
                utility_original_data(),

            synthetic =
                utility_synthetic_data(),

            variables =
                c("income", "gender")
        )

    expect_identical(

        result$variables$variable,

        c(
            "income",
            "gender"
        )
    )

    expect_equal(
        result$summary$n_variables,
        2
    )

    expect_equal(
        result$counts$n_variables_requested,
        2
    )
})


test_that("Utility assessment reports variables available in only one dataset", {

    original =
        utility_original_data()

    synthetic =
        utility_synthetic_data()

    synthetic$income =
        NULL

    synthetic$additional =
        rep(1, nrow(synthetic))

    result =

        .anon_assess_univariate_utility(
            original = original,
            synthetic = synthetic
        )

    expect_identical(
        result$omitted$original_only,
        "income"
    )

    expect_identical(
        result$omitted$synthetic_only,
        "additional"
    )
})


test_that("Utility assessment supports datasets without common variables", {

    result =

        .anon_assess_univariate_utility(

            original =
                data.frame(x = 1:10),

            synthetic =
                data.frame(y = 1:10)
        )

    expect_identical(
        result$status,
        "not_requested"
    )

    expect_equal(
        result$summary$n_variables,
        0
    )

    expect_equal(
        nrow(result$numerical),
        0
    )

    expect_equal(
        nrow(result$categorical),
        0
    )

    expect_false(
        result$assessment$performed
    )
})


#### 13. Statistical Utility Summary ####

test_that("Identical datasets have zero univariate utility differences", {

    data =
        utility_original_data()

    result =

        .anon_assess_univariate_utility(
            original = data,
            synthetic = data
        )

    expect_equal(

        result$summary$
            mean_absolute_standardised_mean_difference,

        0
    )

    expect_equal(
        result$summary$mean_absolute_category_difference,
        0
    )

    expect_equal(
        result$summary$mean_absolute_missing_rate_difference,
        0
    )

    expect_true(
        result$summary$all_compared_classes_preserved
    )

    expect_true(
        result$summary$all_compared_storage_preserved
    )
})


#### 14. Original and Synthetic Data Preservation ####

test_that("Utility assessment does not modify the input datasets", {

    original =
        utility_original_data()

    synthetic =
        utility_synthetic_data()

    original_before =
        original

    synthetic_before =
        synthetic

    result =

        .anon_assess_univariate_utility(
            original = original,
            synthetic = synthetic
        )

    expect_identical(
        original,
        original_before
    )

    expect_identical(
        synthetic,
        synthetic_before
    )

    expect_false(
        result$assessment$original_data_modified
    )

    expect_false(
        result$assessment$synthetic_data_modified
    )
})


#### 15. Statistical Utility Privacy Limitations ####

test_that("Statistical utility does not imply anonymity", {

    result =

        .anon_assess_univariate_utility(

            original =
                utility_original_data(),

            synthetic =
                utility_synthetic_data()
        )

    expect_true(
        result$privacy$local_only
    )

    expect_false(
        result$privacy$guaranteed_anonymous
    )

    expect_false(
        result$privacy$differential_privacy
    )

    expect_false(
        result$privacy$safe_for_external_release
    )
})