######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Conditional Configuration ####

test_that("Default conditional configuration is valid", {

    config = .anon_conditional_config()

    expect_equal(config$bins, 4)

    expect_equal(config$min_stratum, 20)

    expect_equal(config$min_cell, 5)

    expect_equal(config$max_predictor_levels, 30)

    expect_equal(config$min_association, 0.1)

    expect_identical(
        config$on_failure,
        "omit"
    )
})


test_that("Invalid conditional configurations are rejected", {

    expect_error(
        .anon_conditional_config(bins = 1)
    )

    expect_error(
        .anon_conditional_config(min_stratum = 0)
    )

    expect_error(
        .anon_conditional_config(min_cell = 0)
    )

    expect_error(
        .anon_conditional_config(max_predictor_levels = 1)
    )

    expect_error(
        .anon_conditional_config(min_association = -1)
    )

    expect_error(
        .anon_conditional_config(min_association = 2)
    )

    expect_error(
        .anon_conditional_config(on_failure = "invalid")
    )
})


#### 2. Conditional Test Data ####

conditional_test_data = function() {

    data.frame(
        id = 1:400,

        income = rep(
            seq(
                10.5,
                209.5,
                length.out = 200
            ),
            each = 2
        ),

        group = factor(
            rep(
                c("Low", "High"),
                each = 200
            )
        ),

        country = factor(

            c(

                rep(
                    c("A", "B", "C"),
                    times = c(160, 20, 20)
                ),

                rep(
                    c("A", "B", "C"),
                    times = c(20, 160, 20)
                )
            )
        )
    )
}


#### 3. Numerical Predictor Preparation ####

test_that("Numerical predictors are divided into quantile strata", {

    x = 1:100

    specification =
        .anon_conditional_numeric_predictor(x)

    expect_identical(
        specification$kind,
        "numerical"
    )

    expect_equal(
        specification$n_groups,
        4
    )

    expect_equal(
        specification$breaks,
        as.numeric(
            stats::quantile(
                x,
                c(0.25, 0.5, 0.75)
            )
        )
    )

    groups = .anon_conditional_encode(
        x,
        specification
    )

    expect_equal(
        length(groups),
        100
    )

    expect_true(
        all(groups %in% 1:4)
    )
})


test_that("Constant numerical predictors are not used", {

    expect_null(
        .anon_conditional_numeric_predictor(
            rep(1, 100)
        )
    )
})


test_that("Missing and infinite predictors remain unavailable", {

    specification =
        .anon_conditional_numeric_predictor(
            1:100
        )

    result = .anon_conditional_encode(
        c(1, NA, Inf, 100),
        specification
    )

    expect_equal(
        result,
        c(1, NA, NA, 4)
    )
})


#### 4. Categorical Predictor Preparation ####

test_that("Categorical predictors retain sufficiently populated levels", {

    x = factor(
        rep(
            c("A", "B", "Rare"),
            times = c(50, 50, 2)
        )
    )

    specification =
        .anon_conditional_categorical_predictor(
            x,
            "nominal"
        )

    expect_identical(
        specification$labels,
        c("A", "B")
    )

    expect_equal(
        specification$n_groups,
        2
    )

    expect_equal(
        .anon_conditional_encode(
            c("A", "B", "Rare", NA),
            specification
        ),
        c(1, 2, NA, NA)
    )
})


test_that("Excessive predictor cardinality is rejected", {

    x = rep(
        LETTERS[1:10],
        each = 30
    )

    expect_null(
        .anon_conditional_categorical_predictor(
            x,
            "nominal",

            config = .anon_conditional_config(
                max_predictor_levels = 5
            )
        )
    )
})


#### 5. Conditional Group Safeguards ####

test_that("Conditional groups must meet minimum sample size requirements", {

    expect_false(
        .anon_conditional_group_eligible(
            c(3, 5, 5)
        )
    )

    expect_true(
        .anon_conditional_group_eligible(
            c(10, 10, 10)
        )
    )
})


test_that("Small positive conditional cells are rejected", {

    expect_false(
        .anon_conditional_group_eligible(
            c(30, 2, 20)
        )
    )

    expect_true(
        .anon_conditional_group_eligible(
            c(30, 0, 20)
        )
    )
})


#### 6. Conditional Posterior Estimation ####

test_that("Conditional Dirichlet parameters are correctly updated", {

    data = conditional_test_data()

    fitted = .anon_fit_conditional(
        data = data,
        variable = "country",
        predictors = "group"
    )

    expect_true(
        fitted$fitted
    )

    expect_identical(
        fitted$status,
        "fitted_conditional"
    )

    expect_identical(
        fitted$predictor,
        "group"
    )

    expect_equal(
        fitted$n_groups,
        2
    )

    expect_equal(
        fitted$coverage,
        1
    )

    high_group = match(
        "High",
        fitted$specification$labels
    )

    low_group = match(
        "Low",
        fitted$specification$labels
    )

    expect_equal(
        fitted$posteriors[[as.character(high_group)]],
        c(21, 161, 21)
    )

    expect_equal(
        fitted$posteriors[[as.character(low_group)]],
        c(161, 21, 21)
    )
})


#### 7. Conditional Predictor Selection ####

test_that("Predictors with supported statistical associations are selected", {

    data = conditional_test_data()

    data$noise = rep(
        c(FALSE, TRUE),
        times = 200
    )

    fitted = .anon_fit_conditional(
        data = data,
        variable = "country",
        predictors = c(
            "noise",
            "group"
        )
    )

    expect_identical(
        fitted$predictor,
        "group"
    )

    expect_gt(
        fitted$association,
        0
    )

    expect_gt(
        fitted$score,
        0
    )
})


test_that("Identifier variables cannot serve as conditional predictors", {

    data = conditional_test_data()

    fitted = .anon_fit_conditional(
        data = data,
        variable = "country",
        predictors = "id"
    )

    expect_true(fitted$fitted)

    expect_null(
        fitted$predictor
    )

    expect_identical(
        fitted$status,
        "fitted_global"
    )
})


test_that("Conditional models support an explicit empty predictor selection", {

    data = conditional_test_data()

    fitted = .anon_fit_conditional(
        data = data,
        variable = "country",
        predictors = character(0)
    )

    expect_true(fitted$fitted)

    expect_identical(
        fitted$status,
        "fitted_global"
    )

    expect_null(
        fitted$predictor
    )
})


#### 8. Conditional Synthetic Generation ####

test_that("Conditional generation preserves major group differences", {

    data = conditional_test_data()

    fitted = .anon_fit_conditional(
        data = data,
        variable = "country",
        predictors = "group"
    )

    predictor = rep(
        c("Low", "High"),
        each = 1000
    )

    generated = .anon_generate_conditional(
        fitted = fitted,
        predictor = predictor,
        n = 2000,
        seed = 123,

        categorical_config =
            .anon_categorical_config(
                probabilities = "posterior_mean"
            )
    )

    expect_true(
        generated$generated
    )

    expect_equal(
        generated$n_conditional,
        2000
    )

    expect_equal(
        generated$n_fallback,
        0
    )

    expect_gt(
        mean(
            generated$values[predictor == "Low"] ==
                "A"
        ),
        0.7
    )

    expect_gt(
        mean(
            generated$values[predictor == "High"] ==
                "B"
        ),
        0.7
    )
})


test_that("Unavailable predictor groups use the global posterior", {

    data = conditional_test_data()

    fitted = .anon_fit_conditional(
        data = data,
        variable = "country",
        predictors = "group"
    )

    predictor = c(
        "Low",
        "High",
        "Unknown",
        NA
    )

    result = .anon_generate_conditional(
        fitted = fitted,
        predictor = predictor,
        n = 4,
        seed = 123
    )

    expect_true(
        result$generated
    )

    expect_equal(
        result$n_conditional,
        2
    )

    expect_equal(
        result$n_fallback,
        2
    )

    expect_false(
        anyNA(result$values)
    )
})


test_that("Global posterior generation works without predictors", {

    fitted = .anon_fit_conditional(
        data = conditional_test_data(),
        variable = "country",
        predictors = character(0)
    )

    result = .anon_generate_conditional(
        fitted,
        n = 100,
        seed = 123
    )

    expect_true(result$generated)

    expect_identical(
        result$status,
        "generated_global"
    )

    expect_equal(
        result$n_conditional,
        0
    )

    expect_equal(
        result$n_fallback,
        100
    )
})


test_that("Conditional generation is reproducible", {

    fitted = .anon_fit_conditional(
        data = conditional_test_data(),
        variable = "country",
        predictors = "group"
    )

    predictor = rep(
        c("Low", "High"),
        each = 50
    )

    first = .anon_generate_conditional(
        fitted = fitted,
        predictor = predictor,
        n = 100,
        seed = 123
    )

    second = .anon_generate_conditional(
        fitted = fitted,
        predictor = predictor,
        n = 100,
        seed = 123
    )

    expect_identical(
        first$values,
        second$values
    )
})


test_that("Conditional generation preserves factor classes", {

    fitted = .anon_fit_conditional(
        data = conditional_test_data(),
        variable = "country",
        predictors = "group"
    )

    generated = .anon_generate_conditional(
        fitted,
        predictor = rep("Low", 100),
        n = 100,
        seed = 123
    )

    expect_true(
        is.factor(generated$values)
    )

    expect_identical(
        levels(generated$values),
        c("A", "B", "C")
    )
})