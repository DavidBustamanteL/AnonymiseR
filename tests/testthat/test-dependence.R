######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Dependence Configuration ####

test_that("Default dependence configuration is valid", {

    config = .anon_dependence_config()

    expect_equal(config$min_complete, 3L)

    expect_equal(config$max_categories, 50L)

    expect_equal(config$max_kendall_n, 5000L)

    expect_identical(
        config$matrix_use,
        "pairwise.complete.obs"
    )

    expect_equal(config$tolerance, 1e-8)
})


test_that("Custom dependence configuration is supported", {

    config = .anon_dependence_config(
        min_complete = 5L,
        max_categories = 20L,
        max_kendall_n = 100L,
        matrix_use = "complete.obs",
        tolerance = 1e-6
    )

    expect_equal(config$min_complete, 5L)

    expect_equal(config$max_categories, 20L)

    expect_equal(config$max_kendall_n, 100L)

    expect_identical(
        config$matrix_use,
        "complete.obs"
    )

    expect_equal(config$tolerance, 1e-6)
})


test_that("Invalid dependence configurations are rejected", {

    expect_error(
        .anon_dependence_config(min_complete = 1)
    )

    expect_error(
        .anon_dependence_config(min_complete = 2.5)
    )

    expect_error(
        .anon_dependence_config(max_categories = 1)
    )

    expect_error(
        .anon_dependence_config(max_kendall_n = 0)
    )

    expect_error(
        .anon_dependence_config(matrix_use = "invalid")
    )

    expect_error(
        .anon_dependence_config(tolerance = -1)
    )

    expect_error(
        .anon_dependence_config(tolerance = Inf)
    )
})


#### 2. Supported Variable Types ####

test_that("Numerical dependence types are supported", {

    expect_identical(
        .anon_dependence_numeric_types(),
        c(
            "continuous",
            "discrete",
            "count",
            "proportion",
            "date",
            "datetime",
            "duration"
        )
    )
})


test_that("Categorical dependence types are supported", {

    expect_identical(
        .anon_dependence_categorical_types(),
        c(
            "binary",
            "nominal",
            "ordinal"
        )
    )

    expect_false(
        "identifier" %in%
            .anon_dependence_supported_types()
    )

    expect_false(
        "text" %in%
            .anon_dependence_supported_types()
    )

    expect_false(
        "unknown" %in%
            .anon_dependence_supported_types()
    )
})


#### 3. Variable Preparation ####

###### 3.1. Numerical Variables ####

test_that("Numerical preparation removes non-finite values", {

    result = .anon_dependence_numeric(
        c(1, 2, NA, Inf, -Inf, NaN)
    )

    expect_equal(
        result,
        c(1, 2, NA, NA, NA, NA)
    )
})


test_that("Dates retain their numerical ordering", {

    x = as.Date(
        c("2025-01-01", "2025-01-02", NA)
    )

    expect_equal(
        .anon_dependence_numeric(x),
        as.numeric(x)
    )
})


test_that("Durations are expressed in seconds", {

    x = as.difftime(
        c(1, 2, 3),
        units = "hours"
    )

    expect_equal(
        .anon_dependence_numeric(x),
        c(3600, 7200, 10800)
    )
})


###### 3.2. Binary Variables ####

test_that("Logical variables use consistent binary encoding", {

    expect_equal(
        .anon_dependence_binary(
            c(FALSE, TRUE, NA)
        ),
        c(0, 1, NA)
    )
})


test_that("Binary factors respect declared levels", {

    x = factor(
        c("Yes", "No", NA),
        levels = c("No", "Yes")
    )

    expect_equal(
        .anon_dependence_binary(x),
        c(1, 0, NA)
    )
})


test_that("Binary numeric variables use ascending encoding", {

    expect_equal(
        .anon_dependence_binary(
            c(20, 10, 20, NA)
        ),
        c(1, 0, 1, NA)
    )
})


test_that("Binary character variables use consistent encoding", {

    expect_equal(
        .anon_dependence_binary(
            c("B", "A", "B", NA)
        ),
        c(1, 0, 1, NA)
    )
})


test_that("Non-binary inputs are rejected by binary encoding", {

    expect_null(
        .anon_dependence_binary(
            c(1, 2, 3)
        )
    )

    expect_null(
        .anon_dependence_binary(
            c("A", "B", "C")
        )
    )

    expect_null(
        .anon_dependence_binary(
            factor("A", levels = c("A", "B", "C"))
        )
    )
})


###### 3.3. Nominal and Ordinal Variables ####

test_that("Nominal encoding preserves group membership", {

    result = .anon_dependence_nominal(
        c("A", "B", "A", NA, "C")
    )

    expect_equal(
        result,
        c(1, 2, 1, NA, 3)
    )
})


test_that("Ordinal encoding preserves declared ordering", {

    x = ordered(
        c("High", "Low", "Medium", NA),
        levels = c("Low", "Medium", "High")
    )

    expect_equal(
        .anon_dependence_ordinal(x),
        c(3, 1, 2, NA)
    )

    expect_equal(
        .anon_dependence_ordinal(
            c(10, 20, 30)
        ),
        c(10, 20, 30)
    )

    expect_null(
        .anon_dependence_ordinal(
            c("Low", "High")
        )
    )
})


test_that("Unsupported variable types are not encoded", {

    expect_null(
        .anon_dependence_prepare_variable(
            c("A", "B"),
            "text"
        )
    )

    expect_null(
        .anon_dependence_prepare_variable(
            1:5,
            "identifier"
        )
    )
})


#### 4. Complete Observations ####

test_that("Pairwise complete observations are correctly identified", {

    x = c(1, 2, NA, 4, Inf, 6)

    y = c(2, NA, 6, 8, 10, 12)

    expect_identical(
        .anon_dependence_pairwise_complete(x, y),
        c(TRUE, FALSE, FALSE, TRUE, FALSE, TRUE)
    )

    pair = .anon_dependence_pair_data(x, y)

    expect_equal(pair$x, c(1, 4, 6))

    expect_equal(pair$y, c(2, 8, 12))

    expect_equal(pair$n_total, 6)

    expect_equal(pair$n_complete, 3)

    expect_equal(pair$n_incomplete, 3)
})


test_that("Constant variables are correctly identified", {

    expect_true(
        .anon_dependence_constant(
            rep(1, 10)
        )
    )

    expect_true(
        .anon_dependence_constant(
            c(NA_real_, NA_real_)
        )
    )

    expect_false(
        .anon_dependence_constant(
            c(1, 2, 3)
        )
    )
})


#### 5. Numerical Association Measures ####

###### 5.1. Pearson Correlation ####

test_that("Pearson correlation agrees with base R", {

    x = c(2, 4, 6, 8, 10)

    y = c(3, 7, 5, 12, 14)

    expect_equal(
        .anon_dependence_pearson(x, y),
        stats::cor(x, y)
    )

    expect_equal(
        .anon_dependence_pearson(x, x),
        1
    )

    expect_equal(
        .anon_dependence_pearson(x, -x),
        -1
    )
})


test_that("Pearson handles extreme numerical scales", {

    x = c(1, 2, 3, 4) * 1e200

    y = c(2, 4, 6, 8) * 1e200

    expect_equal(
        .anon_dependence_pearson(x, y),
        1
    )

    x = c(1, 2, 3, 4) * 1e-200

    expect_equal(
        .anon_dependence_pearson(x, y),
        1
    )
})


###### 5.2. Spearman Correlation ####

test_that("Spearman correlation agrees with base R", {

    x = c(1, 2, 2, 4, 5)

    y = c(3, 5, 1, 7, 9)

    expect_equal(
        .anon_dependence_spearman(x, y),
        stats::cor(
            x,
            y,
            method = "spearman"
        )
    )

    expect_equal(
        .anon_dependence_spearman(
            1:10,
            (1:10)^2
        ),
        1
    )

    expect_equal(
        .anon_dependence_spearman(
            1:10,
            10:1
        ),
        -1
    )
})


###### 5.3. Kendall Correlation ####

test_that("Kendall correlation agrees with base R", {

    x = c(1, 2, 2, 4, 5)

    y = c(3, 5, 1, 7, 9)

    expect_equal(
        .anon_dependence_kendall(x, y),
        stats::cor(
            x,
            y,
            method = "kendall"
        )
    )

    expect_equal(
        .anon_dependence_kendall(
            1:10,
            1:10
        ),
        1
    )

    expect_equal(
        .anon_dependence_kendall(
            1:10,
            10:1
        ),
        -1
    )
})


test_that("Kendall respects its computational limit", {

    expect_true(
        is.na(
            .anon_dependence_kendall(
                1:20,
                1:20,
                max_n = 10
            )
        )
    )
})


###### 5.4. Undefined Correlations ####

test_that("Undefined correlations return NA", {

    methods = list(
        .anon_dependence_pearson,
        .anon_dependence_spearman,
        .anon_dependence_kendall
    )

    for (method in methods) {

        expect_true(
            is.na(
                method(rep(1, 5), 1:5)
            )
        )

        expect_true(
            is.na(
                method(1:2, 1:2)
            )
        )

        expect_true(
            is.na(
                method(c(1, NA, 3), 1:3)
            )
        )

        expect_true(
            is.na(
                method(c(1, Inf, 3), 1:3)
            )
        )

        expect_true(
            is.na(
                method(1:5, 1:4)
            )
        )
    }
})


###### 5.5. Covariance ####

test_that("Covariance agrees with base R", {

    x = 1:10

    y = 2 * x

    expect_equal(
        .anon_dependence_covariance(x, y),
        stats::cov(x, y)
    )

    expect_equal(
        .anon_dependence_covariance(x, x),
        stats::var(x)
    )

    expect_equal(
        .anon_dependence_covariance(
            x,
            rep(1, 10)
        ),
        0
    )

    expect_true(
        is.na(
            .anon_dependence_covariance(1:2, 1:2)
        )
    )
})


#### 6. Binary Association Measures ####

test_that("Phi measures binary association correctly", {

    x = c(0, 0, 1, 1)

    expect_equal(
        .anon_dependence_phi(x, x),
        1
    )

    expect_equal(
        .anon_dependence_phi(x, 1 - x),
        -1
    )

    expect_equal(
        .anon_dependence_phi(
            x,
            c(0, 1, 0, 1)
        ),
        0
    )

    expect_true(
        is.na(
            .anon_dependence_phi(x, 1:4)
        )
    )
})


test_that("Point-biserial correlation agrees with Pearson", {

    binary = c(0, 0, 0, 1, 1, 1)

    numeric = c(1, 2, 3, 5, 6, 7)

    expect_equal(
        .anon_dependence_point_biserial(
            binary,
            numeric
        ),
        stats::cor(binary, numeric)
    )

    expect_equal(
        .anon_dependence_point_biserial(
            1 - binary,
            numeric
        ),
        -stats::cor(binary, numeric)
    )

    expect_true(
        is.na(
            .anon_dependence_point_biserial(
                1:6,
                numeric
            )
        )
    )
})


#### 7. Categorical Association Measures ####

###### 7.1. Cramer's V ####

test_that("Cramer's V detects perfect association", {

    x = rep(1:3, each = 10)

    expect_equal(
        .anon_dependence_cramers_v(x, x),
        1
    )

    expect_equal(
        .anon_dependence_cramers_v_corrected(x, x),
        1
    )
})


test_that("Cramer's V detects independence", {

    x = rep(1:3, each = 3)

    y = rep(1:3, times = 3)

    expect_equal(
        .anon_dependence_cramers_v(x, y),
        0
    )

    expect_equal(
        .anon_dependence_cramers_v_corrected(x, y),
        0
    )
})


test_that("Cramer's V agrees with the chi-squared statistic", {

    x = rep(1:3, each = 5)

    y = c(
        1, 1, 1, 2, 3,
        1, 2, 2, 2, 3,
        1, 2, 3, 3, 3
    )

    tab = table(x, y)

    chi = suppressWarnings(
        stats::chisq.test(
            tab,
            correct = FALSE
        )
    )

    expected = sqrt(
        as.numeric(chi$statistic) /
            (
                sum(tab) *
                    min(nrow(tab) - 1, ncol(tab) - 1)
            )
    )

    expect_equal(
        .anon_dependence_cramers_v(x, y),
        expected
    )
})


###### 7.2. Bias Correction ####

test_that("Corrected Cramer's V is correctly computed", {

    tab = matrix(
        c(
            20, 5, 5,
            5, 10, 15,
            5, 15, 20
        ),
        nrow = 3,
        byrow = TRUE
    )

    cells = which(
        tab >= 0,
        arr.ind = TRUE
    )

    x = rep(
        cells[, 1],
        times = tab[cells]
    )

    y = rep(
        cells[, 2],
        times = tab[cells]
    )

    chi = suppressWarnings(
        stats::chisq.test(
            tab,
            correct = FALSE
        )
    )

    n = sum(tab)

    phi_squared = as.numeric(
        chi$statistic
    ) / n

    numerator = max(
        0,
        phi_squared - 4 / (n - 1)
    )

    denominator = 2 - 4 / (n - 1)

    expected = sqrt(
        numerator / denominator
    )

    expect_equal(
        .anon_dependence_cramers_v_corrected(x, y),
        expected
    )
})


test_that("Categorical association respects category limits", {

    expect_true(
        is.na(
            .anon_dependence_cramers_v(
                1:20,
                1:20,
                max_categories = 5
            )
        )
    )

    expect_true(
        is.na(
            .anon_dependence_cramers_v_corrected(
                1:20,
                1:20,
                max_categories = 5
            )
        )
    )
})


test_that("Undefined categorical associations return NA", {

    expect_true(
        is.na(
            .anon_dependence_cramers_v(
                rep(1, 10),
                rep(1:2, 5)
            )
        )
    )

    expect_true(
        is.na(
            .anon_dependence_cramers_v_corrected(
                rep(1, 10),
                rep(1:2, 5)
            )
        )
    )
})


#### 8. Mixed Association Measures ####

test_that("Eta detects perfect group separation", {

    categorical = rep(
        1:3,
        each = 4
    )

    numeric = rep(
        c(10, 20, 30),
        each = 4
    )

    expect_equal(
        .anon_dependence_eta(
            categorical,
            numeric
        ),
        1
    )

    expect_equal(
        .anon_dependence_eta_squared(
            categorical,
            numeric
        ),
        1
    )
})


test_that("Eta is zero for equal group means", {

    categorical = rep(
        1:3,
        each = 3
    )

    numeric = rep(
        c(1, 2, 3),
        times = 3
    )

    expect_equal(
        .anon_dependence_eta(
            categorical,
            numeric
        ),
        0
    )
})


test_that("Eta squared agrees with ANOVA sums of squares", {

    categorical = rep(
        1:3,
        each = 4
    )

    numeric = c(
        1, 2, 3, 4,
        3, 4, 5, 6,
        5, 6, 7, 8
    )

    fit = stats::aov(
        numeric ~ factor(categorical)
    )

    sums_of_squares = summary(fit)[[1]][["Sum Sq"]]

    expected = sums_of_squares[1] /
        sum(sums_of_squares)

    expect_equal(
        .anon_dependence_eta_squared(
            categorical,
            numeric
        ),
        expected
    )

    expect_equal(
        .anon_dependence_eta(
            categorical,
            numeric
        )^2,
        expected
    )
})


#### 9. Association Method Selection ####

test_that("Association methods respect variable types", {

    cases = data.frame(
        type_x = c(
            "continuous",
            "count",
            "date",
            "binary",
            "binary",
            "nominal",
            "nominal",
            "nominal",
            "nominal",
            "ordinal",
            "ordinal",
            "ordinal"
        ),
        type_y = c(
            "continuous",
            "continuous",
            "duration",
            "binary",
            "continuous",
            "continuous",
            "nominal",
            "binary",
            "ordinal",
            "ordinal",
            "continuous",
            "binary"
        ),
        expected = c(
            "pearson",
            "pearson",
            "pearson",
            "phi",
            "point_biserial",
            "eta",
            "cramers_v",
            "cramers_v",
            "cramers_v",
            "spearman",
            "spearman",
            "spearman"
        )
    )

    for (i in seq_len(nrow(cases))) {

        expect_identical(
            .anon_dependence_pair_method(
                cases$type_x[i],
                cases$type_y[i]
            ),
            cases$expected[i]
        )

        expect_identical(
            .anon_dependence_pair_method(
                cases$type_y[i],
                cases$type_x[i]
            ),
            cases$expected[i]
        )
    }
})


#### 10. Individual Pairwise Results ####

test_that("Pairwise numerical results contain all three correlations", {

    result = .anon_dependence_variable_pair(
        x = c(1, 2, 3, 4),
        y = c(2, 4, 6, 8),
        variable_x = "x",
        variable_y = "y",
        type_x = "continuous",
        type_y = "continuous"
    )

    expect_equal(nrow(result), 1)

    expect_equal(result$pearson, 1)

    expect_equal(result$spearman, 1)

    expect_equal(result$kendall, 1)

    expect_equal(result$primary_value, 1)

    expect_equal(result$n_complete, 4)

    expect_equal(result$n_incomplete, 0)

    expect_identical(
        result$primary_measure,
        "pearson"
    )

    expect_identical(
        result$status,
        "assessed"
    )
})


test_that("Insufficient and constant variables are explicitly reported", {

    result = .anon_dependence_variable_pair(
        x = c(1, NA, NA),
        y = c(2, 3, 4),
        variable_x = "x",
        variable_y = "y",
        type_x = "continuous",
        type_y = "continuous"
    )

    expect_identical(
        result$status,
        "insufficient_observations"
    )

    expect_true(
        is.na(result$primary_value)
    )

    result = .anon_dependence_variable_pair(
        x = rep(1, 10),
        y = 1:10,
        variable_x = "x",
        variable_y = "y",
        type_x = "continuous",
        type_y = "continuous"
    )

    expect_identical(
        result$status,
        "constant_variable"
    )
})


#### 11. Numerical Dependence Matrices ####

test_that("Numerical matrices agree with base R", {

    data = list(
        x = c(1, 2, 3, 4, 5),
        y = c(2, 4, 3, 8, 10),
        z = c(5, 4, 2, 3, 1)
    )

    types = c(
        x = "continuous",
        y = "continuous",
        z = "continuous"
    )

    result = .anon_dependence_matrices(
        prepared = data,
        variable_types = types
    )

    reference = as.matrix(
        as.data.frame(data)
    )

    expect_equal(
        result$pearson,
        stats::cor(reference)
    )

    expect_equal(
        result$spearman,
        stats::cor(
            reference,
            method = "spearman"
        )
    )

    expect_equal(
        result$kendall,
        stats::cor(
            reference,
            method = "kendall"
        )
    )

    expect_equal(
        result$covariance,
        stats::cov(reference)
    )

    expect_equal(
        unname(result$sample_sizes),
        matrix(5, 3, 3)
    )

    expect_equal(result$n_complete, 5)

    expect_identical(
        result$variables,
        c("x", "y", "z")
    )
})


test_that("Missing observations are handled pairwise", {

    data = list(
        x = c(1, 2, 3, 4, NA, 6),
        y = c(2, 4, 6, NA, 10, 12),
        z = c(6, 5, 4, 3, 2, 1)
    )

    types = c(
        x = "continuous",
        y = "continuous",
        z = "continuous"
    )

    result = .anon_dependence_matrices(
        prepared = data,
        variable_types = types
    )

    reference = as.matrix(
        as.data.frame(data)
    )

    expect_equal(
        result$pearson,
        stats::cor(
            reference,
            use = "pairwise.complete.obs"
        )
    )

    expect_equal(
        result$covariance,
        stats::cov(
            reference,
            use = "pairwise.complete.obs"
        )
    )

    expect_equal(
        result$sample_sizes["x", "y"],
        4
    )

    expect_equal(
        result$sample_sizes["x", "z"],
        5
    )

    expect_equal(
        result$sample_sizes["z", "z"],
        6
    )

    expect_equal(
        result$n_complete,
        4
    )
})


test_that("Complete-case matrices use the same observations", {

    data = list(
        x = c(1, 2, 3, 4, NA, 6),
        y = c(2, 4, 6, NA, 10, 12),
        z = c(6, 5, 4, 3, 2, 1)
    )

    types = c(
        x = "continuous",
        y = "continuous",
        z = "continuous"
    )

    result = .anon_dependence_matrices(
        prepared = data,
        variable_types = types,
        config = .anon_dependence_config(
            matrix_use = "complete.obs"
        )
    )

    reference = as.matrix(
        as.data.frame(data)
    )

    expect_equal(
        result$pearson,
        stats::cor(
            reference,
            use = "complete.obs"
        )
    )

    expect_equal(
        unname(result$sample_sizes),
        matrix(4, 3, 3)
    )

    expect_equal(
        result$n_complete,
        4
    )
})


test_that("Categorical variables are excluded from numerical matrices", {

    data = list(
        x = 1:5,
        y = c(0, 1, 0, 1, 0),
        z = c(1, 2, 3, 1, 2)
    )

    types = c(
        x = "continuous",
        y = "binary",
        z = "nominal"
    )

    result = .anon_dependence_matrices(
        prepared = data,
        variable_types = types
    )

    expect_identical(
        result$variables,
        "x"
    )

    expect_equal(
        dim(result$pearson),
        c(1, 1)
    )

    expect_equal(
        result$pearson[1, 1],
        1
    )
})


#### 12. Matrix Diagnostics ####

###### 12.1. Positive-Definite Matrices ####

test_that("Positive-definite matrices are identified", {

    x = matrix(
        c(1, 0.5, 0.5, 1),
        nrow = 2
    )

    result = .anon_dependence_matrix_diagnostics(x)

    expect_true(result$assessed)

    expect_true(result$symmetric)

    expect_true(result$positive_semidefinite)

    expect_true(result$positive_definite)

    expect_false(result$singular)

    expect_equal(result$rank, 2)

    expect_equal(result$minimum_eigenvalue, 0.5)

    expect_equal(result$maximum_eigenvalue, 1.5)

    expect_equal(result$condition_number, 3)

    expect_identical(result$status, "assessed")
})


###### 12.2. Singular Matrices ####

test_that("Singular matrices are identified", {

    x = matrix(
        1,
        nrow = 3,
        ncol = 3
    )

    result = .anon_dependence_matrix_diagnostics(x)

    expect_true(result$assessed)

    expect_true(result$positive_semidefinite)

    expect_false(result$positive_definite)

    expect_true(result$singular)

    expect_equal(result$rank, 1)

    expect_equal(
        result$condition_number,
        Inf
    )
})


###### 12.3. Indefinite Matrices ####

test_that("Non-positive-semidefinite matrices are identified", {

    x = matrix(
        c(
            1, 0.9, 0.9,
            0.9, 1, -0.9,
            0.9, -0.9, 1
        ),
        nrow = 3
    )

    result = .anon_dependence_matrix_diagnostics(x)

    expect_true(result$assessed)

    expect_false(result$positive_semidefinite)

    expect_false(result$positive_definite)

    expect_lt(result$minimum_eigenvalue, 0)

    expect_identical(
        result$status,
        "not_positive_semidefinite"
    )
})


test_that("Pairwise missingness can generate an indefinite matrix", {

    data = list(
        x = c(
            1:4, 1:4, rep(NA, 4)
        ),
        y = c(
            1:4, rep(NA, 4), 1:4
        ),
        z = c(
            rep(NA, 4), 1:4, 4:1
        )
    )

    types = c(
        x = "continuous",
        y = "continuous",
        z = "continuous"
    )

    matrices = .anon_dependence_matrices(
        prepared = data,
        variable_types = types
    )

    result = .anon_dependence_matrix_diagnostics(
        matrices$pearson
    )

    expect_false(
        result$positive_semidefinite
    )

    expect_equal(
        matrices$n_complete,
        0
    )

    expect_equal(
        matrices$pearson["x", "y"],
        1
    )

    expect_equal(
        matrices$pearson["x", "z"],
        1
    )

    expect_equal(
        matrices$pearson["y", "z"],
        -1
    )
})


###### 12.4. Undefined Matrices ####

test_that("Undefined matrices are handled explicitly", {

    result = .anon_dependence_matrix_diagnostics(
        matrix(
            numeric(0),
            nrow = 0,
            ncol = 0
        )
    )

    expect_false(result$assessed)

    expect_identical(
        result$status,
        "empty_matrix"
    )

    result = .anon_dependence_matrix_diagnostics(
        matrix(
            c(1, NA, NA, 1),
            nrow = 2
        )
    )

    expect_false(result$assessed)

    expect_identical(
        result$status,
        "non_finite_entries"
    )

    result = .anon_dependence_matrix_diagnostics(
        matrix(1, 2, 3)
    )

    expect_identical(
        result$status,
        "non_square_matrix"
    )

    result = .anon_dependence_matrix_diagnostics(
        matrix(c(1, 2, 3, 1), 2)
    )

    expect_identical(
        result$status,
        "non_symmetric_matrix"
    )
})


#### 13. Main Dependence Profiling ####

###### 13.1. Example Data ####

dependence_test_data = function() {

    data.frame(
        id = 1:60,

        income = rep(
            c(10.5, 20.5, 30.5, 40.5, 50.5),
            times = 12
        ),

        height = rep(
            c(150.2, 165.1, 170.5, 180.4, 190.2),
            times = 12
        ),

        employed = rep(
            c(TRUE, FALSE),
            times = 30
        ),

        country = factor(
            rep(
                c("Germany", "France", "Spain"),
                each = 20
            )
        ),

        education = ordered(
            rep(
                c("Low", "Medium", "High"),
                each = 20
            ),
            levels = c("Low", "Medium", "High")
        )
    )
}


###### 13.2. Dependence Profile Structure ####

test_that("Dependence profiling returns its expected structure", {

    data = dependence_test_data()

    result = .anon_profile_dependence(data)

    expect_s3_class(
        result,
        "anonymiser_dependence_profile"
    )

    expect_identical(
        result$status,
        "profiled"
    )

    expect_named(
        result,
        c(
            "status",
            "selection",
            "pairwise",
            "matrices",
            "diagnostics",
            "summary",
            "configuration",
            "encoding",
            "privacy"
        )
    )

    expect_s3_class(
        result$selection,
        "data.frame"
    )

    expect_s3_class(
        result$pairwise,
        "data.frame"
    )

    expect_true(
        is.matrix(
            result$matrices$pearson
        )
    )

    expect_true(
        is.list(result$diagnostics)
    )
})


###### 13.3. Identifier Protection ####

test_that("Potential identifiers are excluded from dependence profiling", {

    data = dependence_test_data()

    result = .anon_profile_dependence(data)

    id = result$selection[
        result$selection$variable == "id",
    ]

    expect_false(id$included)

    expect_false(
        "id" %in% result$pairwise$variable_x
    )

    expect_false(
        "id" %in% result$pairwise$variable_y
    )

    expect_false(
        "id" %in% result$matrices$variables
    )
})


test_that("Manual typing does not bypass identifier protection", {

    data = dependence_test_data()

    result = .anon_profile_dependence(
        data,
        types = list(
            id = "continuous"
        )
    )

    expect_false(
        "id" %in% result$matrices$variables
    )

    expect_false(
        "id" %in% result$pairwise$variable_x
    )

    expect_false(
        "id" %in% result$pairwise$variable_y
    )
})


###### 13.4. Privacy Metadata ####

test_that("Dependence profiles contain privacy metadata", {

    result = .anon_profile_dependence(
        dependence_test_data()
    )

    expect_true(
        result$privacy$local_only
    )

    expect_true(
        result$privacy$aggregate_only
    )

    expect_false(
        result$privacy$raw_observations_retained
    )

    expect_false(
        result$privacy$category_labels_retained
    )

    expect_true(
        result$privacy$potential_identifiers_excluded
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

    expect_false(
        "prepared" %in% names(result)
    )
})


###### 13.5. Summary Consistency ####

test_that("Dependence summaries are internally consistent", {

    result = .anon_profile_dependence(
        dependence_test_data()
    )

    expect_equal(
        result$summary$n_variables,
        6
    )

    expect_equal(
        result$summary$n_included +
            result$summary$n_excluded,
        result$summary$n_variables
    )

    expect_equal(
        result$summary$n_pairs,
        choose(
            result$summary$n_included,
            2
        )
    )

    expect_equal(
        result$summary$n_assessed +
            result$summary$n_not_assessed,
        result$summary$n_pairs
    )

    expect_equal(
        result$summary$n_numeric,
        nrow(result$matrices$pearson)
    )
})


###### 13.6. Missing and Infinite Observations ####

test_that("Dependence profiling handles incomplete numerical data", {

    data = dependence_test_data()

    data$income[1:5] = NA

    data$height[6:10] = Inf

    result = .anon_profile_dependence(data)

    expect_equal(
        result$matrices$sample_sizes[
            "income",
            "height"
        ],
        50
    )

    expect_equal(
        result$matrices$n_complete,
        50
    )
})


###### 13.7. Single Variable Data ####

test_that("Single numerical variables are supported", {

    data = data.frame(
        income = rep(
            c(10.5, 20.5, 30.5),
            times = 10
        )
    )

    result = .anon_profile_dependence(data)

    expect_equal(
        nrow(result$pairwise),
        0
    )

    expect_equal(
        dim(result$matrices$pearson),
        c(1, 1)
    )

    expect_equal(
        result$matrices$pearson[1, 1],
        1
    )
})


###### 13.8. Categorical-Only Data ####

test_that("Categorical-only datasets are supported", {

    data = data.frame(
        group = factor(
            rep(c("A", "B", "C"), 10)
        ),
        employed = rep(
            c(TRUE, FALSE),
            15
        )
    )

    result = .anon_profile_dependence(data)

    expect_equal(
        nrow(result$pairwise),
        1
    )

    expect_equal(
        dim(result$matrices$pearson),
        c(0, 0)
    )

    expect_identical(
        result$diagnostics$pearson$status,
        "empty_matrix"
    )
})


###### 13.9. Only Identifiers ####

test_that("Datasets without eligible variables are supported", {

    data = data.frame(
        id = 1:100
    )

    result = .anon_profile_dependence(data)

    expect_equal(
        result$summary$n_included,
        0
    )

    expect_equal(
        result$summary$n_pairs,
        0
    )

    expect_equal(
        dim(result$matrices$pearson),
        c(0, 0)
    )
})


###### 13.10. Original Data Preservation ####

test_that("Dependence profiling does not modify original data", {

    data = dependence_test_data()

    original = data

    result = .anon_profile_dependence(data)

    expect_identical(
        data,
        original
    )
})


###### 13.11. Deterministic Profiling ####

test_that("Dependence profiling is deterministic", {

    data = dependence_test_data()

    first = .anon_profile_dependence(data)

    second = .anon_profile_dependence(data)

    expect_identical(
        first,
        second
    )
})