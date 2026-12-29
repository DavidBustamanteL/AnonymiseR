#### 1. Utility Configuration ####

###### 1.1. Default Configuration ####

test_that("Public utility configuration uses default settings", {

    configuration = .anon_validate_public_utility()

    expect_true(

        configuration$requested

    )

    expect_true(

        configuration$allow_partial

    )

    expect_null(

        configuration$variables

    )

    expect_equal(

        sum(configuration$weights),

        1

    )

    expect_setequal(

        names(configuration$weights),

        c(

            "distributional",

            "dependence",

            "missingness",

            "missing_dependence"

        )

    )

})


###### 1.2. Custom Configuration ####

test_that("Public utility configuration accepts custom settings", {

    weights = c(

        distributional = 0.30,

        dependence = 0.50,

        missingness = 0.10,

        missing_dependence = 0.10

    )

    configuration = .anon_validate_public_utility(

        assess_utility = TRUE,

        variables = c("income", "height"),

        weights = weights,

        allow_partial = FALSE

    )

    expect_identical(

        configuration$variables,

        c("income", "height")

    )

    expect_equal(

        configuration$weights,

        weights

    )

    expect_false(

        configuration$allow_partial

    )

})


###### 1.3. Invalid Configuration ####

test_that("Invalid public utility configuration is rejected", {

    expect_error(

        .anon_validate_public_utility(

            assess_utility = "yes"

        )

    )

    expect_error(

        .anon_validate_public_utility(

            allow_partial = NA

        )

    )

    expect_error(

        .anon_validate_public_utility(

            variables = c("income", "income")

        )

    )

    expect_error(

        .anon_validate_public_utility(

            variables = NA_character_

        )

    )

    expect_error(

        .anon_validate_public_utility(

            variables = character(0)

        )

    )

    expect_error(

        .anon_validate_public_utility(

            weights = c(distributional = -1)

        )

    )

})


#### 2. Utility Assessment Scope ####

###### 2.1. Default Synthetic Scope ####

test_that("Default utility scope excludes preserved variables", {

    selection = list(

        anonymise = c("income", "height"),

        preserve = "gender",

        exclude = "id",

        transform = "name"

    )

    configuration = .anon_validate_public_utility_scope(

        configuration = .anon_validate_public_utility(),

        selection = selection

    )

    expect_identical(

        configuration$variables,

        c("income", "height")

    )

    expect_identical(

        configuration$scope,

        "synthetic"

    )

})


###### 2.2. Explicit Preserved Variables ####

test_that("Preserved variables may be included explicitly", {

    selection = list(

        anonymise = c("income", "height"),

        preserve = "gender"

    )

    configuration = .anon_validate_public_utility_scope(

        configuration = .anon_validate_public_utility(

            variables = c("income", "gender")

        ),

        selection = selection

    )

    expect_identical(

        configuration$variables,

        c("income", "gender")

    )

    expect_identical(

        configuration$scope,

        "synthetic_and_preserved"

    )

})


###### 2.3. Ineligible Utility Variables ####

test_that("Ineligible variables cannot be assessed", {

    selection = list(

        anonymise = "income",

        preserve = "gender",

        exclude = "id",

        transform = "name"

    )

    for (variable in c("id", "name", "unknown")) {

        expect_error(

            .anon_validate_public_utility_scope(

                configuration = .anon_validate_public_utility(

                    variables = variable

                ),

                selection = selection

            ),

            class = "anonymiser_error"

        )

    }

})


#### 3. Utility Assessment Diagnostics ####

###### 3.1. Complete Variable Coverage ####

test_that("Complete utility coverage is recorded correctly", {

    configuration = list(

        variables = c("income", "height"),

        scope = "synthetic"

    )

    diagnostics = .anon_public_utility_diagnostics(

        configuration = configuration,

        available = c("income", "height"),

        compared = c("income", "height")

    )

    expect_equal(

        diagnostics$variable_coverage,

        1

    )

    expect_equal(

        diagnostics$n_compared,

        2

    )

    expect_length(

        diagnostics$omitted,

        0

    )

    expect_true(

        diagnostics$local_only

    )

    expect_false(

        diagnostics$original_records_retained

    )

})


###### 3.2. Partial Variable Coverage ####

test_that("Incomplete utility coverage identifies omitted variables", {

    configuration = list(

        variables = c("income", "height", "id"),

        scope = "synthetic"

    )

    diagnostics = .anon_public_utility_diagnostics(

        configuration = configuration,

        available = c("income", "height"),

        compared = "income"

    )

    expect_equal(

        diagnostics$n_requested,

        3

    )

    expect_equal(

        diagnostics$n_available,

        2

    )

    expect_equal(

        diagnostics$n_compared,

        1

    )

    expect_equal(

        diagnostics$variable_coverage,

        1 / 3

    )

    expect_identical(

        diagnostics$omitted,

        c("height", "id")

    )

})


###### 3.3. Utility Score Range ####

test_that("Public utility scores must be valid and bounded", {

    expect_true(

        .anon_public_utility_score_available(

            list(score = 75)

        )

    )

    for (score in c(NA_real_, Inf, -1, 101)) {

        expect_false(

            .anon_public_utility_score_available(

                list(score = score)

            )

        )

    }

    expect_false(

        .anon_public_utility_score_available(NULL)

    )

})


#### 4. Unavailable and Disabled Utility ####

###### 4.1. Disabled Utility Assessment ####

test_that("Disabled utility assessment does not execute the engine", {

    configuration = .anon_validate_public_utility_scope(

        configuration = .anon_validate_public_utility(

            assess_utility = FALSE

        ),

        selection = list(

            anonymise = "income",

            preserve = character(0)

        )

    )

    result = .anon_execute_public_statistical_utility(

        original = data.frame(income = 1:10),

        synthetic = data.frame(income = 1:10),

        configuration = configuration

    )

    expect_identical(

        result$status,

        "disabled"

    )

    expect_false(

        result$performed

    )

    expect_false(

        result$assessment_complete

    )

    expect_null(

        result$overall

    )

})


###### 4.2. Unavailable Synthetic Dataset ####

test_that("Unavailable synthetic data prevents utility assessment", {

    configuration = .anon_validate_public_utility_scope(

        configuration = .anon_validate_public_utility(),

        selection = list(

            anonymise = "income",

            preserve = character(0)

        )

    )

    result = .anon_execute_public_statistical_utility(

        original = data.frame(income = 1:10),

        synthetic = NULL,

        configuration = configuration

    )

    expect_identical(

        result$status,

        "unavailable"

    )

    expect_false(

        result$performed

    )

    expect_false(

        result$assessment_complete

    )

    expect_equal(

        result$diagnostics$variable_coverage,

        0

    )

})