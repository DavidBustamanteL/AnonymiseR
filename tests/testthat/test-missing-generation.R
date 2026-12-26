######################################### AnonymiseR #########################################
##############################################################################################

#### 1. Missingness Generation Configuration ####

test_that("Default missingness generation configuration is valid", {

    config = .anon_missing_generation_config()

    expect_identical(
        config$min_pattern_count,
        5L
    )

    expect_identical(
        config$max_patterns,
        1000L
    )

    expect_false(
        config$infinite_as_missing
    )
})

test_that("Custom missingness generation configuration is supported", {

    config =
        .anon_missing_generation_config(
            min_pattern_count = 10,
            max_patterns = 100,
            infinite_as_missing = TRUE
        )

    expect_identical(
        config$min_pattern_count,
        10L
    )

    expect_identical(
        config$max_patterns,
        100L
    )

    expect_true(
        config$infinite_as_missing
    )
})

test_that("Invalid missingness generation configurations are rejected", {

    expect_error(
        .anon_missing_generation_config(
            min_pattern_count = 0
        )
    )

    expect_error(
        .anon_missing_generation_config(
            min_pattern_count = 2.5
        )
    )

    expect_error(
        .anon_missing_generation_config(
            max_patterns = 0
        )
    )

    expect_error(
        .anon_missing_generation_config(
            infinite_as_missing = "yes"
        )
    )
})

#### 2. Supported Missingness Methods ####

test_that("Supported missingness generation methods are correctly defined", {

    expect_identical(
        .anon_missing_generation_methods(),

        c(
            "none",
            "independent",
            "joint"
        )
    )
})

test_that("Unsupported missingness methods are rejected", {

    expect_error(
        .anon_missing_generation_validate_method(
            "unknown"
        )
    )

    expect_error(
        .anon_missing_generation_validate_method(
            "conditional"
        )
    )
})

#### 3. Example Data ####

###### 3.1. Original Example Data ####

missing_generation_original_data = function() {

    data = data.frame(

        age =
            rep(30L, 1000),

        income =
            rep(50000, 1000),

        education =
            factor(
                rep("Bachelor", 1000),

                levels = c(
                    "Primary",
                    "Secondary",
                    "Bachelor"
                )
            ),

        employed =
            rep(TRUE, 1000),

        stringsAsFactors = FALSE
    )

    data$income[1:200] = NA

    data$education[1:100] = NA

    data$employed[301:350] = NA

    data
}

###### 3.2. Complete Synthetic Example Data ####

missing_generation_synthetic_data = function(
    n = 1000
) {

    data.frame(

        age =
            rep(35L, n),

        income =
            rep(55000, n),

        education =
            factor(
                rep("Secondary", n),

                levels = c(
                    "Primary",
                    "Secondary",
                    "Bachelor"
                )
            ),

        employed =
            rep(FALSE, n),

        stringsAsFactors = FALSE
    )
}

#### 4. Missingness Variable Selection ####

test_that("Common variables are selected automatically", {

    original =
        missing_generation_original_data()

    synthetic =
        missing_generation_synthetic_data()

    expect_identical(

        .anon_missing_generation_selection(
            original,
            synthetic
        ),

        names(original)
    )
})

test_that("Explicit variable selections are supported", {

    original =
        missing_generation_original_data()

    synthetic =
        missing_generation_synthetic_data()

    expect_identical(

        .anon_missing_generation_selection(
            original = original,
            synthetic = synthetic,

            variables = c(
                "education",
                "income"
            )
        ),

        c(
            "income",
            "education"
        )
    )
})

test_that("Variables absent from synthetic data cannot be selected", {

    original =
        missing_generation_original_data()

    synthetic =
        missing_generation_synthetic_data()

    synthetic$income = NULL

    expect_error(

        .anon_missing_generation_selection(
            original = original,
            synthetic = synthetic,
            variables = "income"
        ),

        "income"
    )
})

#### 5. Missingness Indicators ####

test_that("Missingness indicators correctly identify NA and NaN", {

    x = c(
        1,
        NA,
        NaN,
        5
    )

    expect_identical(

        .anon_missing_generation_indicator(x),

        c(
            FALSE,
            TRUE,
            TRUE,
            FALSE
        )
    )
})

test_that("Infinite values are optionally classified as missing", {

    x = c(
        1,
        Inf,
        -Inf,
        NA
    )

    expect_identical(

        .anon_missing_generation_indicator(
            x
        ),

        c(
            FALSE,
            FALSE,
            FALSE,
            TRUE
        )
    )

    expect_identical(

        .anon_missing_generation_indicator(
            x,
            infinite_as_missing = TRUE
        ),

        c(
            FALSE,
            TRUE,
            TRUE,
            TRUE
        )
    )
})

test_that("Factor and logical missingness indicators are supported", {

    expect_identical(

        .anon_missing_generation_indicator(
            factor(c("A", NA, "B"))
        ),

        c(
            FALSE,
            TRUE,
            FALSE
        )
    )

    expect_identical(

        .anon_missing_generation_indicator(
            c(TRUE, NA, FALSE)
        ),

        c(
            FALSE,
            TRUE,
            FALSE
        )
    )
})

test_that("Matrix-valued missingness variables are rejected", {

    expect_error(
        .anon_missing_generation_indicator(
            matrix(1:4, nrow = 2)
        ),

        "vector-valued"
    )
})

#### 6. Missingness Matrices ####

test_that("Missingness matrices have correct dimensions and names", {

    data =
        missing_generation_original_data()

    result =
        .anon_missing_generation_matrix(
            data
        )

    expect_true(
        is.matrix(result)
    )

    expect_true(
        is.logical(result)
    )

    expect_equal(
        dim(result),
        c(1000, 4)
    )

    expect_identical(
        colnames(result),
        names(data)
    )

    expect_false(
        anyNA(result)
    )
})

test_that("Missingness matrices correctly count missing observations", {

    data =
        missing_generation_original_data()

    result =
        .anon_missing_generation_matrix(
            data
        )

    expect_equal(

        colSums(result),

        c(
            age = 0,
            income = 200,
            education = 100,
            employed = 50
        )
    )
})

test_that("Missingness matrices support selective variables", {

    data =
        missing_generation_original_data()

    result =
        .anon_missing_generation_matrix(

            data = data,

            variables = c(
                "income",
                "education"
            )
        )

    expect_equal(
        dim(result),
        c(1000, 2)
    )

    expect_identical(

        colnames(result),

        c(
            "income",
            "education"
        )
    )
})

#### 7. Marginal Missingness Probabilities ####

test_that("Missingness probabilities are correctly estimated", {

    data =
        missing_generation_original_data()

    missingness =
        .anon_missing_generation_matrix(
            data
        )

    probabilities =
        .anon_missing_generation_probabilities(
            missingness
        )

    expect_equal(

        probabilities,

        c(
            age = 0,
            income = 0.20,
            education = 0.10,
            employed = 0.05
        )
    )

    expect_true(
        all(probabilities >= 0)
    )

    expect_true(
        all(probabilities <= 1)
    )
})

#### 8. Independent Missingness Model Fitting ####

test_that("Independent missingness models are correctly fitted", {

    data =
        missing_generation_original_data()

    missingness =
        .anon_missing_generation_matrix(
            data
        )

    model =
        .anon_fit_independent_missingness(
            missingness
        )

    expect_s3_class(
        model,
        "anonymiser_independent_missingness"
    )

    expect_identical(
        model$method,
        "independent"
    )

    expect_true(
        model$fitted
    )

    expect_equal(
        model$n_fitted,
        1000
    )

    expect_identical(
        model$variables,
        names(data)
    )

    expect_equal(
        model$probabilities[["income"]],
        0.20
    )
})

#### 9. Joint Missingness Patterns ####

###### 9.1. Pattern Encoding ####

test_that("Joint missingness patterns are correctly encoded", {

    missingness = rbind(

        c(FALSE, FALSE),

        c(TRUE, FALSE),

        c(TRUE, TRUE)
    )

    expect_equal(

        .anon_missing_generation_encode_patterns(
            missingness
        ),

        c(
            "00",
            "10",
            "11"
        )
    )
})

###### 9.2. Pattern Decoding ####

test_that("Joint missingness patterns are correctly decoded", {

    result =
        .anon_missing_generation_decode_patterns(

            patterns = c(
                "00",
                "10",
                "11"
            ),

            variables = c(
                "income",
                "education"
            )
        )

    expect_true(
        is.logical(result)
    )

    expect_equal(
        dim(result),
        c(3, 2)
    )

    expect_identical(

        colnames(result),

        c(
            "income",
            "education"
        )
    )

    expect_identical(

        unname(result[2, ]),

        c(
            TRUE,
            FALSE
        )
    )
})

test_that("Invalid missingness pattern encodings are rejected", {

    expect_error(

        .anon_missing_generation_decode_patterns(
            patterns = "102",

            variables = c(
                "x",
                "y",
                "z"
            )
        ),

        "Invalid"
    )
})

###### 9.3. Pattern Frequency Estimation ####

test_that("Joint missingness pattern frequencies are correctly counted", {

    missingness = rbind(

        c(FALSE, FALSE),

        c(FALSE, FALSE),

        c(TRUE, FALSE),

        c(TRUE, TRUE)
    )

    result =
        .anon_missing_generation_pattern_counts(
            missingness
        )

    expect_equal(
        as.integer(result["00"]),
        2
    )

    expect_equal(
        as.integer(result["10"]),
        1
    )

    expect_equal(
        as.integer(result["11"]),
        1
    )

    expect_equal(
        sum(result),
        4
    )
})

#### 10. Joint Missingness Model Fitting ####

test_that("Joint missingness models are correctly fitted", {

    data =
        missing_generation_original_data()

    missingness =
        .anon_missing_generation_matrix(
            data
        )

    model =
        .anon_fit_joint_missingness(
            missingness
        )

    expect_s3_class(
        model,
        "anonymiser_joint_missingness"
    )

    expect_true(
        model$fitted
    )

    expect_identical(
        model$method,
        "joint"
    )

    expect_equal(
        sum(model$pattern_probabilities),
        1
    )

    expect_equal(
        model$n_patterns,
        4
    )

    expect_equal(
        model$n_suppressed_patterns,
        0
    )

    expect_equal(
        nrow(model$patterns),
        4
    )
})

test_that("Rare missingness patterns are suppressed", {

    missingness = matrix(
        FALSE,
        nrow = 100,
        ncol = 2,

        dimnames = list(
            NULL,
            c("x", "y")
        )
    )

    missingness[1, ] = TRUE

    missingness[2:21, 1] = TRUE

    model =
        .anon_fit_joint_missingness(

            missingness =
                missingness,

            config =
                .anon_missing_generation_config(
                    min_pattern_count = 5
                )
        )

    expect_true(
        model$fitted
    )

    expect_equal(
        model$n_patterns,
        3
    )

    expect_equal(
        model$n_eligible_patterns,
        2
    )

    expect_equal(
        model$n_suppressed_patterns,
        1
    )

    expect_equal(
        model$n_suppressed_observations,
        1
    )

    expect_false(
        any(
            rowSums(model$patterns) == 2
        )
    )

    expect_equal(
        sum(model$pattern_probabilities),
        1
    )
})

test_that("Joint models reject excessive pattern complexity", {

    data =
        missing_generation_original_data()

    missingness =
        .anon_missing_generation_matrix(
            data
        )

    model =
        .anon_fit_joint_missingness(

            missingness =
                missingness,

            config =
                .anon_missing_generation_config(
                    max_patterns = 2
                )
        )

    expect_false(
        model$fitted
    )

    expect_identical(
        model$fallback_reason,
        "too_many_patterns"
    )
})

#### 11. Complete Missingness Model Fitting ####

test_that("Complete independent missingness models are constructed", {

    model =
        .anon_fit_missing_generation(

            data =
                missing_generation_original_data(),

            method = "independent"
        )

    expect_s3_class(
        model,
        "anonymiser_missing_generation_model"
    )

    expect_identical(
        model$method_requested,
        "independent"
    )

    expect_identical(
        model$method_used,
        "independent"
    )

    expect_false(
        model$fallback
    )

    expect_null(
        model$joint
    )
})

test_that("Complete joint missingness models are constructed", {

    model =
        .anon_fit_missing_generation(

            data =
                missing_generation_original_data(),

            method = "joint"
        )

    expect_identical(
        model$method_requested,
        "joint"
    )

    expect_identical(
        model$method_used,
        "joint"
    )

    expect_true(
        model$joint$fitted
    )

    expect_false(
        model$fallback
    )
})

test_that("Joint missingness falls back to independent generation", {

    model =
        .anon_fit_missing_generation(

            data =
                missing_generation_original_data(),

            method = "joint",

            config =
                .anon_missing_generation_config(
                    min_pattern_count = 2000
                )
        )

    expect_identical(
        model$method_requested,
        "joint"
    )

    expect_identical(
        model$method_used,
        "independent"
    )

    expect_true(
        model$fallback
    )

    expect_identical(
        model$fallback_reason,
        "no_eligible_patterns"
    )

    expect_true(
        model$independent$fitted
    )
})

test_that("Missingness generation can be disabled", {

    model =
        .anon_fit_missing_generation(

            data =
                missing_generation_original_data(),

            method = "none"
        )

    expect_identical(
        model$method_used,
        "none"
    )

    expect_null(
        model$independent
    )

    expect_null(
        model$joint
    )
})

#### 12. Independent Missingness Generation ####

test_that("Independent missingness generation preserves dimensions", {

    model =
        .anon_fit_missing_generation(

            data =
                missing_generation_original_data(),

            method = "independent"
        )

    result =
        .anon_generate_missing_mask(
            model = model,
            n = 500,
            seed = 123
        )

    expect_true(
        is.logical(result)
    )

    expect_equal(
        dim(result),
        c(500, 4)
    )

    expect_identical(
        colnames(result),
        model$variables
    )
})

test_that("Independent generation approximately recovers marginal missingness", {

    model =
        .anon_fit_missing_generation(

            data =
                missing_generation_original_data(),

            method = "independent"
        )

    result =
        .anon_generate_missing_mask(
            model = model,
            n = 10000,
            seed = 123
        )

    difference = abs(

        colMeans(result) -
            model$probabilities
    )

    expect_true(
        all(difference < 0.025)
    )

    expect_false(
        any(result[, "age"])
    )
})

test_that("Independent generation supports boundary probabilities", {

    data = data.frame(
        x = rep(NA_real_, 100),
        y = rep(1, 100)
    )

    model =
        .anon_fit_missing_generation(
            data = data,
            method = "independent"
        )

    result =
        .anon_generate_missing_mask(
            model = model,
            n = 50,
            seed = 123
        )

    expect_true(
        all(result[, "x"])
    )

    expect_false(
        any(result[, "y"])
    )
})

#### 13. Joint Missingness Generation ####

test_that("Joint missingness generation preserves requested dimensions", {

    model =
        .anon_fit_missing_generation(

            data =
                missing_generation_original_data(),

            method = "joint"
        )

    result =
        .anon_generate_missing_mask(
            model = model,
            n = 500,
            seed = 123
        )

    expect_equal(
        dim(result),
        c(500, 4)
    )

    expect_identical(
        colnames(result),
        model$variables
    )

    expect_true(
        is.logical(result)
    )
})

test_that("Joint missingness recovers marginal missingness probabilities", {

    model =
        .anon_fit_missing_generation(

            data =
                missing_generation_original_data(),

            method = "joint"
        )

    result =
        .anon_generate_missing_mask(
            model = model,
            n = 10000,
            seed = 123
        )

    expect_true(

        all(
            abs(
                colMeans(result) -
                    model$probabilities
            ) < 0.025
        )
    )
})

test_that("Joint missingness preserves observed co-missingness structure", {

    model =
        .anon_fit_missing_generation(

            data =
                missing_generation_original_data(),

            method = "joint"
        )

    result =
        .anon_generate_missing_mask(
            model = model,
            n = 5000,
            seed = 123
        )

    expect_false(

        any(
            result[, "education"] &
                !result[, "income"]
        )
    )

    expect_false(

        any(
            result[, "income"] &
                result[, "employed"]
        )
    )
})

test_that("Suppressed patterns are not sampled by the joint model", {

    data = data.frame(
        x = rep(1, 100),
        y = rep(1, 100)
    )

    data$x[1:20] = NA

    data$y[1] = NA

    model =
        .anon_fit_missing_generation(
            data = data,
            method = "joint"
        )

    result =
        .anon_generate_missing_mask(
            model = model,
            n = 1000,
            seed = 123
        )

    expect_false(
        any(result[, "y"])
    )
})

#### 14. Random Seed Management ####

test_that("Missingness generation is reproducible with an explicit seed", {

    model =
        .anon_fit_missing_generation(

            data =
                missing_generation_original_data(),

            method = "joint"
        )

    first =
        .anon_generate_missing_mask(
            model = model,
            n = 1000,
            seed = 123
        )

    second =
        .anon_generate_missing_mask(
            model = model,
            n = 1000,
            seed = 123
        )

    expect_identical(
        first,
        second
    )
})

test_that("Explicit seeds preserve the external random number state", {

    .anon_univariate_with_seed(

        seed = 999,

        fun = function() {

            model =
                .anon_fit_missing_generation(

                    data =
                        missing_generation_original_data(),

                    method = "independent"
                )

            before =
                get(
                    ".Random.seed",
                    envir = .GlobalEnv
                )

            .anon_generate_missing_mask(
                model = model,
                n = 100,
                seed = 123
            )

            after =
                get(
                    ".Random.seed",
                    envir = .GlobalEnv
                )

            expect_identical(
                before,
                after
            )
        }
    )
})

#### 15. Missingness Mask Validation ####

test_that("Incorrect missingness mask dimensions are rejected", {

    data = data.frame(
        x = 1:10
    )

    mask = matrix(
        FALSE,
        nrow = 5,
        ncol = 1,

        dimnames = list(
            NULL,
            "x"
        )
    )

    expect_error(

        .anon_missing_generation_validate_mask(
            data,
            mask
        ),

        "number of rows"
    )
})

test_that("Missingness masks must be logical matrices", {

    data = data.frame(
        x = 1:10
    )

    mask = matrix(
        1,
        nrow = 10,
        ncol = 1
    )

    expect_error(

        .anon_missing_generation_validate_mask(
            data,
            mask
        ),

        "logical matrix"
    )
})

test_that("Missing values within masks are rejected", {

    data = data.frame(
        x = 1:10
    )

    mask = matrix(
        NA,
        nrow = 10,
        ncol = 1,

        dimnames = list(
            NULL,
            "x"
        )
    )

    expect_error(

        .anon_missing_generation_validate_mask(
            data,
            mask
        ),

        "cannot contain missing values"
    )
})

test_that("Unknown mask variables are rejected", {

    data = data.frame(
        x = 1:10
    )

    mask = matrix(
        FALSE,
        nrow = 10,
        ncol = 1,

        dimnames = list(
            NULL,
            "y"
        )
    )

    expect_error(

        .anon_missing_generation_validate_mask(
            data,
            mask
        ),

        "unknown variables"
    )
})

#### 16. Class-Preserving Missingness Application ####

test_that("Missingness application preserves numerical and categorical classes", {

    data = data.frame(

        integer =
            1:5,

        continuous =
            as.numeric(1:5),

        categorical =
            factor(
                rep("A", 5),
                levels = c("A", "B")
            ),

        ordinal =
            ordered(
                rep("Low", 5),
                levels = c("Low", "High")
            ),

        binary =
            rep(TRUE, 5),

        date =
            as.Date("2026-01-01") + 0:4
    )

    mask = matrix(
        FALSE,

        nrow = nrow(data),

        ncol = ncol(data),

        dimnames = list(
            NULL,
            names(data)
        )
    )

    mask[1, ] = TRUE

    result =
        .anon_apply_missing_mask(
            data,
            mask
        )

    expect_equal(
        dim(result),
        dim(data)
    )

    expect_identical(
        names(result),
        names(data)
    )

    expect_true(
        all(is.na(result[1, ]))
    )

    for (variable in names(data)) {

        expect_identical(
            class(result[[variable]]),
            class(data[[variable]])
        )

        expect_identical(
            typeof(result[[variable]]),
            typeof(data[[variable]])
        )
    }

    expect_identical(
        levels(result$categorical),
        levels(data$categorical)
    )

    expect_true(
        is.ordered(result$ordinal)
    )
})

test_that("Missingness application does not modify existing input data", {

    data = data.frame(
        x = 1:5
    )

    before = data

    mask = matrix(

        c(
            TRUE,
            FALSE,
            TRUE,
            FALSE,
            FALSE
        ),

        ncol = 1,

        dimnames = list(
            NULL,
            "x"
        )
    )

    result =
        .anon_apply_missing_mask(
            data,
            mask
        )

    expect_identical(
        data,
        before
    )

    expect_equal(
        sum(is.na(result$x)),
        2
    )
})

#### 17. Complete Synthetic Missingness Generation ####

test_that("Complete independent missingness generation works", {

    original =
        missing_generation_original_data()

    synthetic =
        missing_generation_synthetic_data(
            n = 500
        )

    result =
        .anon_generate_missingness(
            original = original,
            synthetic = synthetic,
            method = "independent",
            seed = 123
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
        "independent"
    )

    expect_equal(
        nrow(result$data),
        500
    )

    expect_equal(
        ncol(result$data),
        ncol(synthetic)
    )

    expect_identical(
        names(result$data),
        names(synthetic)
    )

    expect_true(
        result$generation$performed
    )

    expect_true(
        result$generation$missingness_generated
    )

    expect_true(
        result$generation$row_count_preserved
    )

    expect_true(
        result$generation$column_count_preserved
    )
})

test_that("Complete joint missingness generation works", {

    result =
        .anon_generate_missingness(

            original =
                missing_generation_original_data(),

            synthetic =
                missing_generation_synthetic_data(),

            method = "joint",

            seed = 123
        )

    expect_identical(
        result$method_used,
        "joint"
    )

    expect_false(
        result$fallback
    )

    expect_false(

        any(
            is.na(result$data$education) &
                !is.na(result$data$income)
        )
    )

    expect_false(

        any(
            is.na(result$data$income) &
                is.na(result$data$employed)
        )
    )
})

test_that("Missingness generation preserves unselected variables", {

    original =
        missing_generation_original_data()

    synthetic =
        missing_generation_synthetic_data()

    result =
        .anon_generate_missingness(
            original = original,
            synthetic = synthetic,
            variables = "income",
            method = "independent",
            seed = 123
        )

    expect_identical(
        result$variables,
        "income"
    )

    expect_identical(
        result$data$age,
        synthetic$age
    )

    expect_identical(
        result$data$education,
        synthetic$education
    )

    expect_identical(
        result$data$employed,
        synthetic$employed
    )

    expect_true(
        anyNA(result$data$income)
    )
})

test_that("Disabled missingness generation leaves synthetic data unchanged", {

    synthetic =
        missing_generation_synthetic_data()

    result =
        .anon_generate_missingness(

            original =
                missing_generation_original_data(),

            synthetic = synthetic,

            method = "none"
        )

    expect_identical(
        result$data,
        synthetic
    )

    expect_identical(
        result$status,
        "not_requested"
    )

    expect_false(
        result$generation$performed
    )

    expect_false(
        result$generation$missingness_generated
    )
})

test_that("Existing synthetic missing values are not removed", {

    original = data.frame(
        x = 1:100
    )

    synthetic = data.frame(
        x = c(NA_real_, 2:10)
    )

    result =
        .anon_generate_missingness(
            original = original,
            synthetic = synthetic,
            method = "independent",
            seed = 123
        )

    expect_true(
        is.na(result$data$x[1])
    )

    expect_equal(
        result$summary$n_preexisting,
        1
    )

    expect_equal(
        result$summary$n_new_missing,
        0
    )

    expect_equal(
        result$summary$n_final_missing,
        1
    )
})

test_that("Missingness generation supports datasets without common variables", {

    result =
        .anon_generate_missingness(

            original =
                data.frame(x = 1:10),

            synthetic =
                data.frame(y = 1:10),

            method = "joint"
        )

    expect_length(
        result$variables,
        0
    )

    expect_identical(
        result$status,
        "not_requested"
    )

    expect_equal(
        nrow(result$diagnostics),
        0
    )

    expect_identical(
        result$data,
        data.frame(y = 1:10)
    )
})

#### 18. Missingness Generation Diagnostics ####

test_that("Missingness generation diagnostics contain expected information", {

    result =
        .anon_generate_missingness(

            original =
                missing_generation_original_data(),

            synthetic =
                missing_generation_synthetic_data(),

            method = "independent",

            seed = 123
        )

    diagnostics =
        result$diagnostics

    expect_true(
        is.data.frame(diagnostics)
    )

    expect_equal(
        nrow(diagnostics),
        4
    )

    expect_true(
        all(diagnostics$class_preserved)
    )

    expect_true(
        all(diagnostics$storage_preserved)
    )

    expect_true(
        all(diagnostics$absolute_difference >= 0)
    )

    expect_equal(

        diagnostics$missing_rate_difference,

        diagnostics$synthetic_missing_rate -
            diagnostics$original_missing_rate
    )

    expect_equal(

        sum(diagnostics$n_final_missing),

        sum(is.na(result$data))
    )
})

test_that("Missingness generation summary is internally consistent", {

    result =
        .anon_generate_missingness(

            original =
                missing_generation_original_data(),

            synthetic =
                missing_generation_synthetic_data(),

            method = "joint",

            seed = 123
        )

    expect_equal(
        result$summary$n_variables,
        4
    )

    expect_equal(

        result$summary$n_new_missing,

        sum(result$diagnostics$n_new_missing)
    )

    expect_true(
        result$summary$all_classes_preserved
    )

    expect_true(
        result$summary$all_storage_preserved
    )

    expect_true(
        result$summary$mean_absolute_difference < 0.05
    )
})

#### 19. Original Data Preservation ####

test_that("Missingness generation preserves both input datasets", {

    original =
        missing_generation_original_data()

    synthetic =
        missing_generation_synthetic_data()

    original_before = original

    synthetic_before = synthetic

    result =
        .anon_generate_missingness(
            original = original,
            synthetic = synthetic,
            method = "joint",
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

    expect_false(
        result$generation$original_data_modified
    )

    expect_false(
        result$generation$input_synthetic_data_modified
    )
})

#### 20. Privacy and Statistical Limitations ####

test_that("Missingness generation does not establish anonymity", {

    result =
        .anon_generate_missingness(

            original =
                missing_generation_original_data(),

            synthetic =
                missing_generation_synthetic_data(),

            method = "joint",

            seed = 123
        )

    expect_true(
        result$privacy$local_only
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
        result$generation$mechanism_identified
    )

    expect_false(
        result$generation$constraints_reassessed
    )
})