######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Conditional Missingness Configuration ####

test_that("Default conditional missingness configuration is valid", {

    config =
        .anon_missing_conditional_config()

    expect_identical(
        config$min_complete,
        50L
    )

    expect_identical(
        config$min_cell,
        5L
    )

    expect_identical(
        config$max_levels,
        20L
    )

    expect_equal(
        config$min_bic_improvement,
        2
    )

    expect_equal(
        config$max_abs_coefficient,
        15
    )
})


test_that("Invalid conditional configurations are rejected", {

    expect_error(
        .anon_missing_conditional_config(
            min_complete = 0
        )
    )

    expect_error(
        .anon_missing_conditional_config(
            min_cell = 0
        )
    )

    expect_error(
        .anon_missing_conditional_config(
            max_levels = 1
        )
    )

    expect_error(
        .anon_missing_conditional_config(
            min_bic_improvement = -1
        )
    )

    expect_error(
        .anon_missing_conditional_config(
            maxit = 0
        )
    )
})


#### 2. Complete Missingness Methods ####

test_that("Complete missingness generation supports four methods", {

    expect_identical(

        .anon_missing_generation_complete_methods(),

        c(
            "none",
            "independent",
            "joint",
            "conditional"
        )
    )
})


#### 3. Conditional Missingness Example Data ####

###### 3.1. Original Example Data ####

missing_conditional_original_data = function() {

    data = data.frame(

        age =
            rep(
                c(25L, 60L),
                each = 200
            ),

        group =
            factor(
                rep(
                    c("A", "B"),
                    each = 200
                )
            ),

        constant =
            rep(1, 400),

        income =
            rep(50000, 400)
    )

    data$income[1:20] =
        NA

    data$income[201:340] =
        NA

    data
}


###### 3.2. Synthetic Example Data ####

missing_conditional_synthetic_data = function(
    n = 2000
) {

    half =
        n %/% 2L

    data.frame(

        age = c(
            rep(25L, half),
            rep(60L, n - half)
        ),

        group = factor(
            c(
                rep("A", half),
                rep("B", n - half)
            )
        ),

        constant =
            rep(1, n),

        income =
            rep(55000, n)
    )
}


#### 4. Predictor Validation ####

test_that("Valid conditional predictor specifications are accepted", {

    predictors = list(

        income =
            c(
                "age",
                "group"
            )
    )

    expect_identical(

        .anon_missing_conditional_validate_predictors(
            predictors = predictors,
            variables = "income",

            available = c(
                "income",
                "age",
                "group"
            )
        ),

        predictors
    )
})


test_that("Invalid conditional predictors are rejected", {

    expect_error(

        .anon_missing_conditional_validate_predictors(

            predictors = list(
                income = "unknown"
            ),

            variables = "income",

            available =
                c("income", "age")
        ),

        "unknown"
    )

    expect_error(

        .anon_missing_conditional_validate_predictors(

            predictors = list(
                income = "income"
            ),

            variables = "income",

            available =
                c("income", "age")
        ),

        "own missingness"
    )

    expect_error(

        .anon_missing_conditional_validate_predictors(

            predictors = list(
                income = c("age", "age")
            ),

            variables = "income",

            available =
                c("income", "age")
        ),

        "unique"
    )
})


#### 5. Numerical Conditional Model Fitting ####

test_that("Conditional missingness models support numerical predictors", {

    original =
        missing_conditional_original_data()

    result =

        .anon_fit_conditional_missingness(
            data = original,
            variables = "income",

            predictors = list(
                income = "age"
            )
        )

    expect_s3_class(
        result,
        "anonymiser_conditional_missingness"
    )

    expect_identical(
        result$method_used,
        "conditional"
    )

    expect_equal(
        result$n_fitted_models,
        1
    )

    expect_identical(
        result$models$income$predictor,
        "age"
    )

    expect_true(
        result$models$income$converged
    )

    expect_false(
        result$fallback
    )
})


test_that("Numerical predictions recover conditional missingness probabilities", {

    model =

        .anon_fit_conditional_missingness(

            data =
                missing_conditional_original_data(),

            variables = "income",

            predictors = list(
                income = "age"
            )
        )

    probabilities =

        .anon_missing_conditional_predict(
            model$models$income,
            c(25, 60)
        )

    expect_equal(
        probabilities,
        c(0.10, 0.70),
        tolerance = 0.001
    )

    expect_true(
        probabilities[2] >
            probabilities[1]
    )
})


#### 6. Categorical Conditional Model Fitting ####

test_that("Conditional missingness models support categorical predictors", {

    result =

        .anon_fit_conditional_missingness(

            data =
                missing_conditional_original_data(),

            variables = "income",

            predictors = list(
                income = "group"
            )
        )

    expect_identical(
        result$method_used,
        "conditional"
    )

    expect_identical(
        result$models$income$specification$family,
        "categorical"
    )

    expect_identical(

        result$models$income$specification$levels,

        c(
            "A",
            "B"
        )
    )
})


test_that("Categorical conditional probabilities are correctly recovered", {

    model =

        .anon_fit_conditional_missingness(

            data =
                missing_conditional_original_data(),

            variables = "income",

            predictors = list(
                income = "group"
            )
        )

    probabilities =

        .anon_missing_conditional_predict(
            model$models$income,
            c("A", "B", "Unknown", NA)
        )

    expect_equal(
        probabilities[1:2],
        c(0.10, 0.70),
        tolerance = 0.001
    )

    expect_true(
        all(is.na(probabilities[3:4]))
    )
})


#### 7. Predictor Selection ####

test_that("Conditional predictor selection rejects constant predictors", {

    result =

        .anon_fit_conditional_missingness(

            data =
                missing_conditional_original_data(),

            variables = "income",

            predictors = list(
                income = c(
                    "constant",
                    "age"
                )
            )
        )

    expect_equal(
        result$n_fitted_models,
        1
    )

    expect_identical(
        result$models$income$predictor,
        "age"
    )

    expect_true(
        result$models$income$bic_improvement > 0
    )
})


test_that("Identifier-like variables are not eligible predictors", {

    data =
        missing_conditional_original_data()

    data$id =
        seq_len(nrow(data))

    result =

        .anon_fit_conditional_missingness(
            data = data,
            variables = "income",

            predictors = list(
                income = "id"
            )
        )

    expect_equal(
        result$n_fitted_models,
        0
    )

    expect_identical(
        result$method_used,
        "independent"
    )
})


#### 8. Conditional Model Fallback ####

test_that("Uninformative predictors trigger independent fallback", {

    result =

        .anon_fit_conditional_missingness(

            data =
                missing_conditional_original_data(),

            variables = "income",

            predictors = list(
                income = "constant"
            )
        )

    expect_identical(
        result$method_requested,
        "conditional"
    )

    expect_identical(
        result$method_used,
        "independent"
    )

    expect_true(
        result$fallback
    )

    expect_null(
        result$models$income
    )
})


test_that("Conditional generation without predictors falls back safely", {

    result =

        .anon_fit_conditional_missingness(

            data =
                missing_conditional_original_data(),

            variables = "income"
        )

    expect_identical(
        result$method_used,
        "independent"
    )

    expect_true(
        result$fallback
    )
})


test_that("Perfectly separated categorical predictors are rejected", {

    data = data.frame(

        group =
            factor(
                rep(
                    c("A", "B"),
                    each = 100
                )
            ),

        income =
            c(
                rep(1, 100),
                rep(NA_real_, 100)
            )
    )

    result =

        .anon_fit_conditional_missingness(
            data = data,
            variables = "income",

            predictors = list(
                income = "group"
            )
        )

    expect_equal(
        result$n_fitted_models,
        0
    )

    expect_true(
        result$fallback
    )
})


#### 9. Conditional Missingness Generation ####

test_that("Conditional missingness depends on synthetic predictor values", {

    original =
        missing_conditional_original_data()

    synthetic =
        missing_conditional_synthetic_data(
            n = 10000
        )

    model =

        .anon_fit_conditional_missingness(
            data = original,
            variables = "income",

            predictors = list(
                income = "age"
            )
        )

    result =

        .anon_generate_conditional_missing_mask(
            model = model,
            synthetic = synthetic,
            seed = 123
        )

    young = mean(
        result$mask[
            synthetic$age == 25,
            "income"
        ]
    )

    old = mean(
        result$mask[
            synthetic$age == 60,
            "income"
        ]
    )

    expect_true(
        abs(young - 0.10) < 0.03
    )

    expect_true(
        abs(old - 0.70) < 0.03
    )

    expect_true(
        old > young
    )

    expect_equal(
        result$diagnostics$n_conditional,
        10000
    )

    expect_equal(
        result$diagnostics$n_fallback,
        0
    )
})


test_that("Unavailable synthetic predictor values trigger observation-level fallback", {

    model =

        .anon_fit_conditional_missingness(

            data =
                missing_conditional_original_data(),

            variables = "income",

            predictors = list(
                income = "age"
            )
        )

    synthetic =
        missing_conditional_synthetic_data(
            n = 100
        )

    synthetic$age[1:20] =
        NA

    result =

        .anon_generate_conditional_missing_mask(
            model = model,
            synthetic = synthetic,
            seed = 123
        )

    expect_equal(
        result$diagnostics$n_conditional,
        80
    )

    expect_equal(
        result$diagnostics$n_fallback,
        20
    )

    expect_false(
        anyNA(result$mask)
    )
})


test_that("Conditional missingness is reproducible", {

    model =

        .anon_fit_conditional_missingness(

            data =
                missing_conditional_original_data(),

            variables = "income",

            predictors = list(
                income = "age"
            )
        )

    synthetic =
        missing_conditional_synthetic_data()

    first =

        .anon_generate_conditional_missing_mask(
            model,
            synthetic,
            seed = 123
        )

    second =

        .anon_generate_conditional_missing_mask(
            model,
            synthetic,
            seed = 123
        )

    expect_identical(
        first,
        second
    )
})


#### 10. Compositional Missingness Generation ####

###### 10.1. Example Compositional Data ####

missing_composition_test_data = function(
    n = 1000
) {

    data.frame(

        housing =
            rep(0.40, n),

        food =
            rep(0.30, n),

        transport =
            rep(0.20, n),

        other =
            rep(0.10, n)
    )
}


###### 10.2. Compositional Group Validation ####

test_that("Valid composition groups are accepted", {

    data =
        missing_composition_test_data()

    groups = list(
        expenditure = names(data)
    )

    expect_identical(

        .anon_missing_generation_validate_groups(
            groups = groups,
            original = data,
            synthetic = data,
            variables = names(data)
        ),

        groups
    )
})


test_that("Partially selected composition groups are rejected", {

    data =
        missing_composition_test_data()

    expect_error(

        .anon_missing_generation_validate_groups(

            groups = list(
                expenditure = names(data)
            ),

            original = data,

            synthetic = data,

            variables = c(
                "housing",
                "food"
            )
        ),

        "selected together"
    )
})


###### 10.3. Synchronized Composition Missingness ####

test_that("Composition groups receive synchronized missing values", {

    original =
        missing_composition_test_data()

    synthetic =
        missing_composition_test_data(
            n = 5000
        )

    original$housing[1:200] =
        NA

    result =

        .anon_generate_missingness_complete(
            original = original,
            synthetic = synthetic,
            method = "independent",

            groups = list(
                expenditure = names(original)
            ),

            seed = 123
        )

    counts =
        rowSums(
            is.na(result$data)
        )

    expect_true(
        all(counts %in% c(0, 4))
    )

    expect_true(
        abs(mean(counts == 4) - 0.20) < 0.025
    )

    expect_true(
        result$group_diagnostics$synchronized
    )

    expect_equal(
        result$group_diagnostics$n_partial_rows,
        0
    )
})


test_that("Complete compositions preserve their totals after missingness generation", {

    original =
        missing_composition_test_data()

    original$housing[1:100] =
        NA

    result =

        .anon_generate_missingness_complete(

            original = original,

            synthetic =
                missing_composition_test_data(),

            method = "joint",

            groups = list(
                expenditure = names(original)
            ),

            seed = 123
        )

    complete =
        stats::complete.cases(
            result$data
        )

    expect_true(
        any(complete)
    )

    expect_equal(

        unname(
            rowSums(
                result$data[
                    complete,
                    ,
                    drop = FALSE
                ]
            )
        ),

        rep(1, sum(complete)),
        tolerance = 1e-8
    )
})


#### 11. Structural Constraint Reassessment ####

test_that("Missingness constraint reassessment identifies unknown checks", {

    before =
        data.frame(
            income = c(10, 20, 30)
        )

    after =
        before

    after$income[1] =
        NA

    result =

        .anon_missing_generation_reassess_constraints(
            before = before,
            after = after,

            constraints = list(
                income = list(min = 0)
            )
        )

    expect_true(
        result$performed
    )

    expect_identical(
        result$status,
        "partially_assessed"
    )

    expect_false(
        result$all_constraints_verified
    )
})


test_that("Structural reassessment detects observed violations", {

    before =
        data.frame(
            income = c(10, 20, 30)
        )

    after =
        before

    after$income[1] =
        -10

    result =

        .anon_missing_generation_reassess_constraints(
            before = before,
            after = after,

            constraints = list(
                income = list(min = 0)
            )
        )

    expect_identical(
        result$status,
        "violations_detected"
    )

    expect_false(
        result$all_constraints_verified
    )
})


test_that("Fully evaluated valid constraints are correctly recognised", {

    data =
        data.frame(
            income = c(10, 20, 30)
        )

    result =

        .anon_missing_generation_reassess_constraints(
            before = data,
            after = data,

            constraints = list(
                income = list(min = 0)
            )
        )

    expect_identical(
        result$status,
        "satisfied"
    )

    expect_true(
        result$all_constraints_verified
    )
})


#### 12. Missingness Dependency Assessment ####

test_that("Phi correlation recognises perfect co-missingness", {

    x = c(
        TRUE,
        TRUE,
        FALSE,
        FALSE
    )

    expect_equal(

        .anon_missing_generation_phi(
            x,
            x
        ),

        1
    )

    expect_equal(

        .anon_missing_generation_phi(
            x,
            !x
        ),

        -1
    )
})


test_that("Constant missingness indicators have undefined correlation", {

    expect_true(

        is.na(

            .anon_missing_generation_phi(
                rep(FALSE, 10),
                rep(TRUE, 10)
            )
        )
    )
})


test_that("Identical missingness structures have zero utility differences", {

    data =
        data.frame(
            x = c(NA, NA, 1, 2),
            y = c(NA, NA, 3, 4)
        )

    result =

        .anon_assess_missingness_dependence(
            original = data,
            synthetic = data
        )

    expect_s3_class(
        result,
        "anonymiser_missingness_dependence"
    )

    expect_equal(
        result$summary$n_pairs,
        1
    )

    expect_equal(
        result$summary$n_comparable,
        1
    )

    expect_equal(
        result$summary$mean_absolute_phi_difference,
        0
    )

    expect_equal(
        result$summary$mean_absolute_joint_difference,
        0
    )
})


#### 13. Complete Missingness Generation ####

test_that("Complete conditional missingness generation works", {

    result =

        .anon_generate_missingness_complete(

            original =
                missing_conditional_original_data(),

            synthetic =
                missing_conditional_synthetic_data(),

            variables = "income",

            method = "conditional",

            predictors = list(
                income = "age"
            ),

            seed = 123
        )

    expect_s3_class(
        result,
        "anonymiser_complete_missing_generation"
    )

    expect_s3_class(
        result,
        "anonymiser_missing_generation"
    )

    expect_identical(
        result$status,
        "generated"
    )

    expect_identical(
        result$method_used,
        "conditional"
    )

    expect_true(
        result$generation$conditional_models_fitted
    )

    expect_true(
        result$generation$dependence_utility_assessed
    )

    expect_true(
        result$generation$row_count_preserved
    )

    expect_true(
        result$generation$column_count_preserved
    )

    expect_false(
        result$fallback
    )

    expect_true(
        anyNA(result$data$income)
    )
})


test_that("Complete generation preserves unselected synthetic variables", {

    synthetic =
        missing_conditional_synthetic_data()

    result =

        .anon_generate_missingness_complete(

            original =
                missing_conditional_original_data(),

            synthetic = synthetic,

            variables = "income",

            method = "conditional",

            predictors = list(
                income = "age"
            ),

            seed = 123
        )

    expect_identical(
        result$data$age,
        synthetic$age
    )

    expect_identical(
        result$data$group,
        synthetic$group
    )

    expect_identical(
        result$data$constant,
        synthetic$constant
    )
})


test_that("Complete engine supports all existing missingness methods", {

    for (
        method in c(
            "none",
            "independent",
            "joint"
        )
    ) {

        result =

            .anon_generate_missingness_complete(

                original =
                    missing_conditional_original_data(),

                synthetic =
                    missing_conditional_synthetic_data(),

                variables =
                    "income",

                method =
                    method,

                seed = 123
            )

        expect_identical(
            result$method_used,
            method
        )

        expect_equal(
            nrow(result$data),
            2000
        )
    }
})


test_that("Missingness dependence assessment can be disabled", {

    result =

        .anon_generate_missingness_complete(

            original =
                missing_conditional_original_data(),

            synthetic =
                missing_conditional_synthetic_data(),

            method = "independent",

            assess_dependence =
                FALSE,

            seed = 123
        )

    expect_null(
        result$dependence_utility
    )

    expect_false(
        result$generation$dependence_utility_assessed
    )
})


test_that("Complete missingness generation integrates structural reassessment", {

    result =

        .anon_generate_missingness_complete(

            original =
                missing_conditional_original_data(),

            synthetic =
                missing_conditional_synthetic_data(),

            method = "conditional",

            predictors = list(
                income = "age"
            ),

            constraints = list(
                income = list(
                    min = 0
                )
            ),

            seed = 123
        )

    expect_true(
        result$generation$constraints_reassessed
    )

    expect_identical(

        result$constraint_assessment$status,

        "partially_assessed"
    )

    expect_false(
        result$constraint_assessment$all_constraints_verified
    )
})


#### 14. Privacy and Input Preservation ####

test_that("Complete missingness generation leaves the input datasets unchanged", {

    original =
        missing_conditional_original_data()

    synthetic =
        missing_conditional_synthetic_data()

    original_before =
        original

    synthetic_before =
        synthetic

    result =

        .anon_generate_missingness_complete(
            original = original,
            synthetic = synthetic,
            method = "conditional",

            predictors = list(
                income = "age"
            ),

            seed = 123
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

    expect_false(
        result$generation$mechanism_identified
    )
})