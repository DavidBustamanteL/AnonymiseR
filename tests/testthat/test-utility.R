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


#### 16. Distributional Utility Configuration ####

test_that("Default distributional utility configuration is valid", {

    config =
        .anon_utility_distribution_config()

    expect_equal(
        sum(config$weights),
        1
    )

    expect_equal(
        config$weights[["distributional"]],
        0.40
    )

    expect_equal(
        config$weights[["dependence"]],
        0.30
    )

    expect_equal(
        config$weights[["missingness"]],
        0.20
    )

    expect_equal(
        config$weights[["missing_dependence"]],
        0.10
    )

    expect_identical(
        config$min_complete,
        10L
    )

    expect_false(
        config$allow_partial_score
    )
})


test_that("Custom utility weights are normalised", {

    config =

        .anon_utility_distribution_config(

            weights = c(
                distributional = 4,
                dependence = 3,
                missingness = 2,
                missing_dependence = 1
            )
        )

    expect_equal(
        sum(config$weights),
        1
    )

    expect_equal(
        config$weights[["distributional"]],
        0.40
    )
})


test_that("Invalid distributional utility configurations are rejected", {

    expect_error(
        .anon_utility_distribution_config(
            min_complete = 1
        )
    )

    expect_error(
        .anon_utility_distribution_config(
            max_pairs = 0
        )
    )

    expect_error(
        .anon_utility_distribution_config(
            max_categories = 1
        )
    )

    expect_error(
        .anon_utility_distribution_config(
            weights = c(1, 2, 3, 4)
        )
    )

    expect_error(

        .anon_utility_distribution_config(

            weights = c(
                distributional = 0,
                dependence = 0,
                missingness = 0,
                missing_dependence = 0
            )
        )
    )
})


#### 17. Empirical Distribution Comparison ####

test_that("Empirical distribution functions are correctly calculated", {

    result =

        .anon_utility_empirical_distributions(
            original = c(1, 2),
            synthetic = c(2, 3)
        )

    expect_equal(
        result$support,
        c(1, 2, 3)
    )

    expect_equal(
        result$original_cdf,
        c(0.5, 1, 1)
    )

    expect_equal(
        result$synthetic_cdf,
        c(0, 0.5, 1)
    )
})


#### 18. Kolmogorov-Smirnov Distance ####

test_that("Identical distributions have zero KS distance", {

    expect_equal(

        .anon_utility_ks_distance(
            1:10,
            1:10
        ),

        0
    )
})


test_that("Disjoint distributions have maximum KS distance", {

    expect_equal(

        .anon_utility_ks_distance(
            1:10,
            11:20
        ),

        1
    )
})


test_that("KS distance supports unequal sample sizes", {

    expect_equal(

        .anon_utility_ks_distance(
            c(1, 2),
            c(1, 1, 2, 2)
        ),

        0
    )
})


test_that("KS distance is symmetric", {

    first =
        .anon_utility_ks_distance(
            1:10,
            5:20
        )

    second =
        .anon_utility_ks_distance(
            5:20,
            1:10
        )

    expect_equal(
        first,
        second
    )
})


#### 19. Wasserstein Distance ####

test_that("Identical numerical distributions have zero Wasserstein distance", {

    expect_equal(

        .anon_utility_wasserstein_distance(
            1:10,
            1:10
        ),

        0
    )
})


test_that("Wasserstein distance recovers location shifts", {

    expect_equal(

        .anon_utility_wasserstein_distance(
            1:10,
            6:15
        ),

        5
    )
})


test_that("Wasserstein distance supports unequal sample sizes", {

    expect_equal(

        .anon_utility_wasserstein_distance(
            c(0, 2),
            c(1)
        ),

        1
    )

    expect_equal(

        .anon_utility_wasserstein_distance(
            c(0, 2),
            c(0, 0, 2, 2)
        ),

        0
    )
})


test_that("Wasserstein distance handles constant distributions", {

    expect_equal(

        .anon_utility_wasserstein_distance(
            rep(1, 10),
            rep(5, 10)
        ),

        4
    )

    expect_equal(

        .anon_utility_wasserstein_distance(
            rep(1, 10),
            rep(1, 10)
        ),

        0
    )
})


test_that("Undefined numerical distributions return missing distances", {

    expect_true(

        is.na(

            .anon_utility_wasserstein_distance(
                c(NA_real_, Inf),
                1:10
            )
        )
    )

    expect_true(

        is.na(

            .anon_utility_ks_distance(
                c(NA_real_, Inf),
                1:10
            )
        )
    )
})


#### 20. Normalised Wasserstein Distance ####

test_that("Normalised Wasserstein distance is bounded", {

    result =

        .anon_utility_normalised_wasserstein(
            original = 1:10,
            synthetic = 5:20
        )

    expect_true(
        result >= 0
    )

    expect_true(
        result <= 1
    )
})


test_that("Normalised Wasserstein distance is invariant to common rescaling", {

    first =

        .anon_utility_normalised_wasserstein(
            1:10,
            5:20
        )

    second =

        .anon_utility_normalised_wasserstein(
            (1:10) * 100,
            (5:20) * 100
        )

    expect_equal(
        first,
        second
    )
})


test_that("Normalised Wasserstein distance handles constant values", {

    expect_equal(

        .anon_utility_normalised_wasserstein(
            rep(1, 5),
            rep(1, 10)
        ),

        0
    )

    expect_equal(

        .anon_utility_normalised_wasserstein(
            rep(1, 5),
            rep(2, 10)
        ),

        1
    )
})


#### 21. Total Variation Distance ####

test_that("Identical categorical distributions have zero total variation", {

    expect_equal(

        .anon_utility_total_variation(
            c(0.5, 0.5),
            c(0.5, 0.5)
        ),

        0
    )
})


test_that("Total variation is correctly calculated", {

    expect_equal(

        .anon_utility_total_variation(
            c(0.5, 0.5),
            c(0.75, 0.25)
        ),

        0.25
    )

    expect_equal(

        .anon_utility_total_variation(
            c(1, 0),
            c(0, 1)
        ),

        1
    )
})


test_that("Invalid probability distributions are rejected", {

    expect_error(

        .anon_utility_total_variation(
            c(-0.1, 1.1),
            c(0.5, 0.5)
        )
    )

    expect_error(

        .anon_utility_total_variation(
            c(0.2, 0.2),
            c(0.5, 0.5)
        )
    )

    expect_error(

        .anon_utility_total_variation(
            c(0.5, 0.5),
            c(0.3, 0.3, 0.4)
        )
    )
})


#### 22. Jensen-Shannon Divergence ####

test_that("Identical distributions have zero Jensen-Shannon divergence", {

    expect_equal(

        .anon_utility_jensen_shannon(
            c(0.5, 0.5),
            c(0.5, 0.5)
        ),

        0
    )
})


test_that("Disjoint distributions have maximum Jensen-Shannon divergence", {

    expect_equal(

        .anon_utility_jensen_shannon(
            c(1, 0),
            c(0, 1)
        ),

        1
    )
})


test_that("Jensen-Shannon divergence is symmetric", {

    first =

        .anon_utility_jensen_shannon(
            c(0.4, 0.6),
            c(0.8, 0.2)
        )

    second =

        .anon_utility_jensen_shannon(
            c(0.8, 0.2),
            c(0.4, 0.6)
        )

    expect_equal(
        first,
        second
    )

    expect_true(
        first >= 0 &&
        first <= 1
    )
})


test_that("KL divergence identifies incompatible support", {

    expect_equal(

        .anon_utility_kl_divergence(
            c(1, 0),
            c(0, 1)
        ),

        Inf
    )
})


#### 23. Individual Distributional Utility ####

test_that("Numerical distributional utility is correctly assessed", {

    result =

        .anon_utility_assess_distributional(
            original = 1:10,
            synthetic = 1:10,
            variable = "income",
            family = "numeric"
        )

    expect_equal(
        result$ks_distance,
        0
    )

    expect_equal(
        result$wasserstein_distance,
        0
    )

    expect_equal(
        result$distribution_distance,
        0
    )

    expect_true(
        is.na(result$total_variation)
    )
})


test_that("Categorical distributional utility includes different categories", {

    result =

        .anon_utility_assess_distributional(
            original = c("A", "A"),
            synthetic = c("B", "B"),
            variable = "category",
            family = "categorical"
        )

    expect_equal(
        result$total_variation,
        1
    )

    expect_equal(
        result$jensen_shannon,
        1
    )

    expect_equal(
        result$distribution_distance,
        1
    )

    expect_true(
        is.na(result$ks_distance)
    )
})


#### 24. Multivariate Association Measures ####

###### 24.1. Pearson and Spearman Correlation ####

test_that("Pearson correlation identifies perfect linear associations", {

    expect_equal(

        .anon_utility_correlation(
            x = 1:20,
            y = (1:20) * 2
        ),

        1
    )

    expect_equal(

        .anon_utility_correlation(
            x = 1:20,
            y = -(1:20)
        ),

        -1
    )
})


test_that("Spearman correlation identifies monotonic associations", {

    expect_equal(

        .anon_utility_correlation(
            x = 1:20,
            y = (1:20)^3,
            method = "spearman"
        ),

        1
    )
})


test_that("Constant numerical variables have undefined associations", {

    expect_true(

        is.na(

            .anon_utility_correlation(
                x = 1:20,
                y = rep(1, 20)
            )
        )
    )
})


###### 24.2. Cramer's V ####

test_that("Corrected Cramer's V identifies perfect categorical associations", {

    x = rep(
        c("A", "B"),
        each = 50
    )

    expect_equal(

        .anon_utility_cramers_v(
            x,
            x
        ),

        1
    )
})


test_that("Corrected Cramer's V identifies balanced independence", {

    x = rep(
        c("A", "B"),
        each = 50
    )

    y = rep(
        c("X", "Y"),
        times = 50
    )

    expect_equal(

        .anon_utility_cramers_v(
            x,
            y
        ),

        0
    )
})


test_that("Excessive categorical cardinality is rejected", {

    expect_true(

        is.na(

            .anon_utility_cramers_v(
                x = as.character(1:100),

                y = rep(
                    c("A", "B"),
                    times = 50
                ),

                max_categories = 10
            )
        )
    )
})


###### 24.3. Correlation Ratio ####

test_that("Correlation ratio identifies perfect mixed associations", {

    expect_equal(

        .anon_utility_eta(

            numeric =
                rep(
                    c(10, 20),
                    each = 50
                ),

            categorical =
                rep(
                    c("A", "B"),
                    each = 50
                )
        ),

        1
    )
})


test_that("Correlation ratio identifies identical group means", {

    expect_equal(

        .anon_utility_eta(

            numeric =
                rep(
                    c(1, 2),
                    times = 50
                ),

            categorical =
                rep(
                    c("A", "B"),
                    each = 50
                )
        ),

        0
    )
})


#### 25. Multivariate Statistical Utility ####

test_that("Identical datasets preserve multivariate associations", {

    data =
        utility_original_data()

    univariate =

        .anon_assess_univariate_utility(
            original = data,
            synthetic = data
        )

    result =

        .anon_assess_multivariate_utility(
            original = data,
            synthetic = data,
            univariate = univariate
        )

    expect_s3_class(
        result,
        "anonymiser_multivariate_utility"
    )

    expect_true(
        result$summary$n_pairs_compared > 0
    )

    expect_equal(
        result$summary$mean_normalised_difference,
        0
    )

    expect_true(

        all(

            result$pairwise$measure %in%

                c(
                    "pearson",
                    "spearman",
                    "cramers_v",
                    "eta"
                )
        )
    )
})


test_that("Reversed correlations produce maximum normalised differences", {

    original = data.frame(
        x = 1:20,
        y = 1:20
    )

    synthetic = data.frame(
        x = 1:20,
        y = -(1:20)
    )

    result =

        .anon_utility_compare_associations(
            original = original,
            synthetic = synthetic,
            variable_1 = "x",
            variable_2 = "y",
            family_1 = "numeric",
            family_2 = "numeric",
            pair_id = 1L,

            config =
                .anon_utility_distribution_config()
        )

    expect_equal(
        result$original,
        c(1, 1)
    )

    expect_equal(
        result$synthetic,
        c(-1, -1)
    )

    expect_equal(
        result$normalised_difference,
        c(1, 1)
    )
})


test_that("Excessive pair counts trigger the configured assessment limit", {

    data =
        utility_original_data()

    univariate =

        .anon_assess_univariate_utility(
            original = data,
            synthetic = data
        )

    result =

        .anon_assess_multivariate_utility(

            original = data,

            synthetic = data,

            univariate = univariate,

            config =
                .anon_utility_distribution_config(
                    max_pairs = 1
                )
        )

    expect_identical(
        result$status,
        "too_many_pairs"
    )

    expect_equal(
        nrow(result$pairwise),
        0
    )
})


#### 26. Missingness Dependency Utility ####

test_that("Identical missingness structures have zero dependency distance", {

    data = data.frame(

        x =
            c(NA, NA, 1, 2),

        y =
            c(NA, NA, 3, 4)
    )

    assessment =

        .anon_assess_missingness_dependence(
            original = data,
            synthetic = data
        )

    expect_equal(

        .anon_utility_missing_dependence_distance(
            assessment
        ),

        0
    )
})


test_that("Missingness dependency utility supports complete datasets", {

    data = data.frame(
        x = 1:10,
        y = 11:20
    )

    assessment =

        .anon_assess_missingness_dependence(
            original = data,
            synthetic = data
        )

    expect_equal(

        .anon_utility_missing_dependence_distance(
            assessment
        ),

        0
    )
})


#### 27. Overall Statistical Utility Score ####

test_that("Identical statistical properties receive maximum utility", {

    result =

        .anon_utility_overall_score(

            distances = c(
                distributional = 0,
                dependence = 0,
                missingness = 0,
                missing_dependence = 0
            )
        )

    expect_equal(
        result$score,
        100
    )

    expect_identical(
        result$status,
        "complete"
    )

    expect_true(
        result$complete
    )

    expect_equal(
        result$weight_coverage,
        1
    )
})


test_that("Maximum statistical differences receive zero utility", {

    result =

        .anon_utility_overall_score(

            distances = c(
                distributional = 1,
                dependence = 1,
                missingness = 1,
                missing_dependence = 1
            )
        )

    expect_equal(
        result$score,
        0
    )
})


test_that("Overall utility correctly applies component weights", {

    result =

        .anon_utility_overall_score(

            distances = c(
                distributional = 0.20,
                dependence = 0.10,
                missingness = 0.05,
                missing_dependence = 0
            )
        )

    expect_equal(
        result$score,
        88
    )

    expect_equal(
        sum(
            result$components$effective_weight
        ),
        1
    )
})


test_that("Unavailable positively weighted components prevent complete scores", {

    result =

        .anon_utility_overall_score(

            distances = c(
                distributional = 0.10,
                dependence = NA_real_,
                missingness = 0.05,
                missing_dependence = 0
            )
        )

    expect_true(
        is.na(result$score)
    )

    expect_identical(
        result$status,
        "unavailable"
    )

    expect_false(
        result$complete
    )

    expect_equal(
        result$weight_coverage,
        0.70
    )
})


test_that("Partial utility scores require explicit authorisation", {

    result =

        .anon_utility_overall_score(

            distances = c(
                distributional = 0.10,
                dependence = NA_real_,
                missingness = 0.05,
                missing_dependence = 0
            ),

            config =
                .anon_utility_distribution_config(
                    allow_partial_score = TRUE
                )
        )

    expect_identical(
        result$status,
        "partial"
    )

    expect_equal(
        result$weight_coverage,
        0.70
    )

    expect_equal(

        result$score,

        100 *
            (
                1 -
                0.05 / 0.70
            )
    )

    expect_equal(
        sum(
            result$components$effective_weight
        ),
        1
    )
})


test_that("Invalid component distances are rejected", {

    expect_error(

        .anon_utility_overall_score(

            distances = c(
                distributional = 1.2,
                dependence = 0,
                missingness = 0,
                missing_dependence = 0
            )
        )
    )
})


#### 28. Complete Statistical Utility Assessment ####

test_that("Complete statistical utility engine returns expected components", {

    result =

        .anon_assess_statistical_utility(

            original =
                utility_original_data(),

            synthetic =
                utility_synthetic_data()
        )

    expect_s3_class(
        result,
        "anonymiser_statistical_utility"
    )

    expect_s3_class(
        result$univariate,
        "anonymiser_univariate_utility"
    )

    expect_s3_class(
        result$multivariate,
        "anonymiser_multivariate_utility"
    )

    expect_true(
        is.data.frame(
            result$distributional
        )
    )

    expect_true(
        result$assessment$univariate_assessed
    )

    expect_true(
        result$assessment$distributional_assessed
    )

    expect_true(
        result$assessment$multivariate_assessed
    )

    expect_true(
        result$assessment$missing_dependence_assessed
    )

    expect_false(
        result$assessment$analytical_assessed
    )
})


test_that("Identical datasets receive maximum overall statistical utility", {

    data =
        utility_original_data()

    result =

        .anon_assess_statistical_utility(
            original = data,
            synthetic = data
        )

    expect_equal(
        result$overall$score,
        100,
        tolerance = 1e-8
    )

    expect_identical(
        result$overall$status,
        "complete"
    )

    expect_equal(
        result$summary$distributional$mean_distribution_distance,
        0
    )

    expect_equal(
        result$multivariate$summary$mean_normalised_difference,
        0
    )
})


test_that("Single-variable assessment does not imply complete multivariate utility", {

    result =

        .anon_assess_statistical_utility(

            original =
                utility_original_data(),

            synthetic =
                utility_synthetic_data(),

            variables =
                "income"
        )

    expect_false(
        result$assessment$multivariate_assessed
    )

    expect_false(
        result$assessment$missing_dependence_assessed
    )

    expect_true(
        result$assessment$distributional_assessed
    )

    expect_true(
        is.na(result$overall$score)
    )

    expect_false(
        result$assessment$overall_score_available
    )
})


test_that("Complete statistical utility supports explicitly partial scores", {

    result =

        .anon_assess_statistical_utility(

            original =
                utility_original_data(),

            synthetic =
                utility_synthetic_data(),

            variables =
                "income",

            distribution_config =
                .anon_utility_distribution_config(
                    allow_partial_score = TRUE
                )
        )

    expect_true(
        is.finite(result$overall$score)
    )

    expect_identical(
        result$overall$status,
        "partial"
    )

    expect_true(
        result$overall$weight_coverage < 1
    )
})


#### 29. Statistical Utility Privacy and Preservation ####

test_that("Complete statistical utility assessment preserves both input datasets", {

    original =
        utility_original_data()

    synthetic =
        utility_synthetic_data()

    original_before =
        original

    synthetic_before =
        synthetic

    result =

        .anon_assess_statistical_utility(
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


#### 30. Analytical Utility Configuration ####

test_that("Default analytical utility configuration is valid", {

    config =
        .anon_utility_analytical_config()

    expect_equal(
        config$conf_level,
        0.95
    )

    expect_identical(
        config$min_complete,
        30L
    )

    expect_true(
        config$assess_prediction
    )
})


test_that("Invalid analytical configurations are rejected", {

    expect_error(
        .anon_utility_analytical_config(
            conf_level = 1
        )
    )

    expect_error(
        .anon_utility_analytical_config(
            min_complete = 0
        )
    )

    expect_error(
        .anon_utility_analytical_config(
            sign_tolerance = -1
        )
    )
})


#### 31. EconR Backend Management ####

test_that("Supported EconR analytical models are correctly defined", {

    expect_identical(

        .anon_utility_analytical_models(),

        c(
            "lm",
            "logit",
            "probit"
        )
    )
})


test_that("EconR availability is represented by a logical value", {

    expect_type(
        .anon_utility_econr_available(),
        "logical"
    )
})


#### 32. Analytical Example Data ####

utility_analytical_test_data = function(
    n = 500
) {

    .anon_univariate_with_seed(

        seed = 123,

        fun = function() {

            age =
                sample(
                    18:65,
                    n,
                    replace = TRUE
                )

            education =
                factor(
                    sample(
                        c("Low", "High"),
                        n,
                        replace = TRUE
                    )
                )

            income =

                1000 +
                50 * age +
                500 * (education == "High") +
                stats::rnorm(n, 0, 500)

            probability =

                stats::plogis(
                    -2 +
                    0.04 * age +
                    0.5 * (education == "High")
                )

            employed =
                stats::rbinom(
                    n,
                    1,
                    probability
                )

            data.frame(
                age = age,
                education = education,
                income = income,
                employed = employed
            )
        }
    )
}


#### 33. Analytical Model Validation ####

test_that("Valid analytical models are accepted", {

    expect_silent(

        .anon_utility_validate_analytical_models(

            list(

                income_model = list(
                    formula = income ~ age + education,
                    model = "lm"
                ),

                employment_model = list(
                    formula = employed ~ age + education,
                    model = "logit"
                )
            )
        )
    )
})


test_that("Unsupported analytical models are rejected", {

    expect_error(

        .anon_utility_validate_analytical_model(

            list(
                formula = income ~ age,
                model = "unknown"
            )
        )
    )
})


test_that("Unavailable analytical variables are rejected", {

    data =
        utility_analytical_test_data()

    expect_error(

        .anon_utility_analytical_variables(
            formula = income ~ unknown,
            original = data,
            synthetic = data
        ),

        "unknown"
    )
})


#### 34. Analytical Data Preparation ####

test_that("Analytical data preparation removes incomplete observations", {

    data =
        utility_analytical_test_data()

    data$income[1:20] =
        NA

    result =

        .anon_utility_prepare_analytical_data(

            original = data,

            synthetic = data,

            specification = list(
                formula = income ~ age + education,
                model = "lm"
            )
        )

    expect_equal(
        result$n_original_complete,
        480
    )

    expect_equal(
        result$n_synthetic_complete,
        480
    )

    expect_false(
        anyNA(result$original)
    )
})


test_that("Binary response preparation supports logical outcomes", {

    result =

        .anon_utility_prepare_binary_response(
            original = c(TRUE, FALSE),
            synthetic = c(FALSE, TRUE)
        )

    expect_identical(
        result$original,
        c(1L, 0L)
    )

    expect_identical(
        result$synthetic,
        c(0L, 1L)
    )
})


test_that("Categorical binary outcomes support explicit events", {

    result =

        .anon_utility_prepare_binary_response(

            original =
                factor(
                    c("Yes", "No")
                ),

            synthetic =
                factor(
                    c("No", "Yes")
                ),

            event =
                "Yes"
        )

    expect_identical(
        result$original,
        c(1L, 0L)
    )

    expect_identical(
        result$synthetic,
        c(0L, 1L)
    )

    expect_identical(
        result$event,
        "Yes"
    )
})


test_that("Categorical predictors retain common reference levels", {

    result =

        .anon_utility_harmonise_predictor(

            original =
                factor(
                    c("A", "B"),
                    levels = c("A", "B")
                ),

            synthetic =
                factor(
                    c("A", "B"),
                    levels = c("B", "A")
                )
        )

    expect_identical(
        levels(result$original),
        levels(result$synthetic)
    )
})


#### 35. Econometric Coefficient Utility ####

test_that("Sample size standard error normalisation is correctly calculated", {

    expect_equal(

        .anon_utility_normalise_standard_error(
            std_error = 2,
            n_original = 400,
            n_synthetic = 100
        ),

        1
    )
})


test_that("Coefficient direction supports numerical tolerance", {

    expect_equal(

        .anon_utility_coefficient_direction(
            c(-1, 0, 1e-10, 1)
        ),

        c(-1, 0, 0, 1)
    )
})


test_that("Confidence interval overlaps are correctly calculated", {

    expect_equal(

        .anon_utility_interval_overlap(
            lower_original = 0,
            upper_original = 4,
            lower_synthetic = 2,
            upper_synthetic = 6
        ),

        2
    )

    expect_equal(

        .anon_utility_interval_overlap(
            lower_original = 0,
            upper_original = 1,
            lower_synthetic = 2,
            upper_synthetic = 3
        ),

        0
    )
})


#### 36. Predictive Utility Metrics ####

test_that("Perfect linear predictions have zero errors", {

    result =

        .anon_utility_linear_prediction_metrics(
            observed = 1:10,
            predicted = 1:10
        )

    expect_equal(
        result[["rmse"]],
        0
    )

    expect_equal(
        result[["mae"]],
        0
    )

    expect_equal(
        result[["r_squared"]],
        1
    )
})


test_that("Binary predictive utility is correctly calculated", {

    result =

        .anon_utility_binary_prediction_metrics(
            observed = c(0, 1),
            predicted = c(0.1, 0.9)
        )

    expect_equal(
        result[["brier"]],
        0.01
    )

    expect_equal(
        result[["accuracy"]],
        1
    )

    expect_equal(
        result[["log_loss"]],
        -log(0.9)
    )
})


test_that("Unavailable predictions produce undefined metrics", {

    result =

        .anon_utility_linear_prediction_metrics(
            observed = 1:10,
            predicted = rep(NA_real_, 10)
        )

    expect_equal(
        result[["n"]],
        0
    )

    expect_true(
        is.na(result[["rmse"]])
    )
})


#### 37. EconR Model Integration ####

###### 37.1. Linear Regression ####

test_that("EconR linear regression integration works", {

    skip_if_not_installed("EconR")

    data =
        utility_analytical_test_data()

    specification = list(
        formula = income ~ age + education,
        model = "lm"
    )

    result =

        .anon_utility_assess_analytical_model(
            original = data,
            synthetic = data,
            specification = specification
        )

    expect_identical(
        result$status,
        "assessed"
    )

    expect_equal(
        result$summary$coefficient_mae,
        0,
        tolerance = 1e-8
    )

    expect_equal(
        result$summary$direction_agreement,
        1
    )

    expect_equal(
        result$sample$n_original_complete,
        500
    )

    expect_equal(
        result$sample$n_synthetic_complete,
        500
    )

    expect_true(
        nrow(result$coefficients) > 0
    )

    expect_true(

        all(
            is.finite(
                result$prediction$original_in_sample
            )
        )
    )
})


###### 37.2. Logit Regression ####

test_that("EconR logit regression integration works", {

    skip_if_not_installed("EconR")

    data =
        utility_analytical_test_data()

    result =

        .anon_utility_assess_analytical_model(

            original = data,

            synthetic = data,

            specification = list(
                formula = employed ~ age + education,
                model = "logit"
            )
        )

    expect_identical(
        result$status,
        "assessed"
    )

    expect_equal(
        result$summary$coefficient_mae,
        0,
        tolerance = 1e-8
    )

    expect_true(
        "brier" %in%
            result$prediction$metric
    )
})


###### 37.3. Probit Regression ####

test_that("EconR probit regression integration works", {

    skip_if_not_installed("EconR")

    data =
        utility_analytical_test_data()

    result =

        .anon_utility_assess_analytical_model(

            original = data,

            synthetic = data,

            specification = list(
                formula = employed ~ age + education,
                model = "probit"
            )
        )

    expect_identical(
        result$status,
        "assessed"
    )

    expect_equal(
        result$summary$coefficient_mae,
        0,
        tolerance = 1e-8
    )

    expect_true(
        "log_loss" %in%
            result$prediction$metric
    )
})


#### 38. Complete Analytical Utility Assessment ####

test_that("Multiple EconR analytical models can be assessed", {

    skip_if_not_installed("EconR")

    data =
        utility_analytical_test_data()

    result =

        .anon_assess_analytical_utility(

            original = data,

            synthetic = data,

            models = list(

                income = list(
                    formula = income ~ age + education,
                    model = "lm"
                ),

                employment = list(
                    formula = employed ~ age + education,
                    model = "logit"
                )
            )
        )

    expect_s3_class(
        result,
        "anonymiser_analytical_utility"
    )

    expect_identical(
        result$backend,
        "EconR"
    )

    expect_equal(
        result$summary$n_assessed,
        2
    )

    expect_equal(
        result$summary$n_failed,
        0
    )

    expect_true(
        result$assessment$analytical_assessed
    )

    expect_false(
        result$assessment$model_objects_retained
    )

    expect_false(
        result$assessment$valid_original_population_inference
    )
})


test_that("Analytical model failures are recorded independently", {

    skip_if_not_installed("EconR")

    data =
        utility_analytical_test_data()

    result =

        .anon_assess_analytical_utility(

            original = data,

            synthetic = data,

            models = list(

                valid = list(
                    formula = income ~ age,
                    model = "lm"
                ),

                invalid = list(
                    formula = income ~ unknown,
                    model = "lm"
                )
            )
        )

    expect_identical(
        result$status,
        "partially_assessed"
    )

    expect_equal(
        result$summary$n_assessed,
        1
    )

    expect_equal(
        result$summary$n_failed,
        1
    )
})


test_that("Analytical assessment can be omitted without requiring EconR", {

    data =
        utility_analytical_test_data()

    result =

        .anon_assess_analytical_utility(
            original = data,
            synthetic = data
        )

    expect_identical(
        result$status,
        "not_requested"
    )

    expect_equal(
        result$summary$n_models,
        0
    )

    expect_false(
        result$assessment$performed
    )
})


#### 39. Statistical and Analytical Utility Integration ####

test_that("Complete statistical utility supports EconR analytical models", {

    skip_if_not_installed("EconR")

    data =
        utility_analytical_test_data()

    result =

        .anon_assess_statistical_utility(

            original = data,

            synthetic = data,

            models = list(

                income = list(
                    formula = income ~ age + education,
                    model = "lm"
                )
            )
        )

    expect_s3_class(
        result$analytical,
        "anonymiser_analytical_utility"
    )

    expect_true(
        result$assessment$analytical_assessed
    )

    expect_equal(
        result$analytical$summary$n_assessed,
        1
    )

    expect_equal(
        result$overall$score,
        100,
        tolerance = 1e-8
    )

    expect_true(
        result$analytical$privacy$local_only
    )

    expect_false(
        result$analytical$privacy$safe_for_external_release
    )
})