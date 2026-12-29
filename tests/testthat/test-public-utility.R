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


#### 5. Analytical Utility Configuration ####

###### 5.1. Optional Analytical Utility ####

test_that("Analytical utility is optional by default", {

    configuration =

        .anon_validate_public_analytical_utility()

    expect_false(

        configuration$requested

    )

    expect_length(

        configuration$models,

        0

    )

})


###### 5.2. Supported Econometric Models ####

test_that("Public analytical utility accepts supported econometric models", {

    models = list(

        linear = list(

            formula = income ~ children,

            model = "lm"

        ),

        logistic = list(

            formula = employed ~ children,

            model = "logit"

        ),

        probit = list(

            formula = employed ~ children,

            model = "probit"

        )

    )

    configuration = .anon_validate_public_analytical_utility(

        models = models

    )

    expect_true(

        configuration$requested

    )

    expect_length(

        configuration$models,

        3

    )

    expect_identical(

        names(configuration$models),

        names(models)

    )

    expect_identical(

        configuration$models$linear$model,

        "lm"

    )

    expect_identical(

        configuration$models$logistic$model,

        "logit"

    )

    expect_identical(

        configuration$models$probit$model,

        "probit"

    )

})


###### 5.3. Invalid Econometric Model Specifications ####

test_that("Invalid public econometric model specifications are rejected", {

    expect_error(

        .anon_validate_public_analytical_models(

            models = list(

                list(

                    formula = income ~ children,

                    model = "lm"

                )

            )

        )

    )

    expect_error(

        .anon_validate_public_analytical_models(

            models = list(

                invalid = list(

                    formula = income ~ children,

                    model = "unsupported"

                )

            )

        )

    )

    expect_error(

        .anon_validate_public_analytical_models(

            models = list(

                invalid = list(

                    formula = ~ children,

                    model = "lm"

                )

            )

        )

    )

    expect_error(

        .anon_validate_public_analytical_models(

            models = list(

                invalid = list(

                    formula = income ~ .,

                    model = "lm"

                )

            )

        )

    )

})


###### 5.4. Formula Environment Protection ####

test_that("Analytical formulas do not retain local data environments", {

    original = data.frame(

        income = 1:100,

        children = rep(0:4, 20)

    )

    specification = list(

        income_model = list(

            formula = income ~ children,

            model = "lm"

        )

    )

    models = .anon_validate_public_analytical_models(

        specification

    )

    expect_identical(

        environment(models$income_model$formula),

        asNamespace("stats")

    )

    metadata = .anon_public_analytical_specifications(

        models

    )

    expect_type(

        metadata$income_model$formula,

        "character"

    )

    expect_identical(

        metadata$income_model$formula,

        "income ~ children"

    )

    expect_false(

        inherits(metadata$income_model$formula, "formula")

    )

})


#### 6. Analytical Utility Variable Scope ####

###### 6.1. Eligible Analytical Variables ####

test_that("Analytical models may use synthetic and preserved variables", {

    configuration = .anon_validate_public_analytical_utility(

        models = list(

            income_model = list(

                formula = income ~ children + gender,

                model = "lm"

            )

        )

    )

    selection = list(

        anonymise = c("income", "children"),

        preserve = "gender",

        exclude = "id"

    )

    expect_no_error(

        .anon_validate_public_analytical_scope(

            configuration = configuration,

            selection = selection

        )

    )

})


###### 6.2. Ineligible Analytical Variables ####

test_that("Excluded variables are rejected from analytical models", {

    configuration = .anon_validate_public_analytical_utility(

        models = list(

            income_model = list(

                formula = income ~ id,

                model = "lm"

            )

        )

    )

    selection = list(

        anonymise = "income",

        preserve = "gender",

        exclude = "id"

    )

    expect_error(

        .anon_validate_public_analytical_scope(

            configuration = configuration,

            selection = selection

        ),

        class = "anonymiser_error"

    )

})


#### 7. Analytical Utility Availability ####

###### 7.1. Unavailable EconR Backend ####

test_that("Unavailable EconR does not cause analytical execution failure", {

    data = data.frame(

        income = seq_len(100),

        children = rep(0:4, 20)

    )

    configuration = .anon_validate_public_analytical_utility(

        models = list(

            income_model = list(

                formula = income ~ children,

                model = "lm"

            )

        )

    )

    result = .anon_execute_public_analytical_utility(

        original = data,

        synthetic = data,

        configuration = configuration,

        backend_available = FALSE

    )

    expect_identical(

        result$status,

        "unavailable"

    )

    expect_false(

        result$backend_available

    )

    expect_false(

        result$performed

    )

    expect_false(

        result$assessment_complete

    )

    expect_equal(

        result$summary$n_unavailable,

        1

    )

    expect_equal(

        result$summary$n_failed,

        0

    )

    expect_identical(

        result$models$income_model$reason,

        "econr_unavailable"

    )

})


###### 7.2. Missing Synthetic Model Variables ####

test_that("Missing synthetic model variables are reported independently", {

    original = data.frame(

        income = seq_len(100),

        children = rep(0:4, 20)

    )

    synthetic = original["income"]

    configuration = .anon_validate_public_analytical_utility(

        models = list(

            income_model = list(

                formula = income ~ children,

                model = "lm"

            )

        )

    )

    result = .anon_execute_public_analytical_utility(

        original = original,

        synthetic = synthetic,

        configuration = configuration,

        backend_available = TRUE

    )

    expect_identical(

        result$status,

        "unavailable"

    )

    expect_identical(

        result$models$income_model$reason,

        "required_variables_unavailable"

    )

    expect_equal(

        result$summary$n_unavailable,

        1

    )

    expect_false(

        result$assessment_complete

    )

})


#### 8. Analytical Utility Summary ####

###### 8.1. Partial Analytical Model Coverage ####

test_that("Analytical summary distinguishes model outcomes", {

    models = list(

        complete = list(

            name = "complete",

            model = "lm",

            status = "compared",

            n_coefficients = 3L,

            n_compared = 3L,

            coefficient_coverage = 1

        ),

        partial = list(

            name = "partial",

            model = "logit",

            status = "partially_compared",

            n_coefficients = 3L,

            n_compared = 2L,

            coefficient_coverage = 2 / 3

        ),

        unavailable = list(

            name = "unavailable",

            model = "probit",

            status = "unavailable",

            n_coefficients = 0L,

            n_compared = 0L,

            coefficient_coverage = 0

        ),

        failed = list(

            name = "failed",

            model = "lm",

            status = "failed",

            n_coefficients = 0L,

            n_compared = 0L,

            coefficient_coverage = 0

        )

    )

    summary = .anon_summarise_public_analytical_utility(

        models

    )

    expect_equal(

        summary$n_requested,

        4

    )

    expect_equal(

        summary$n_compared,

        1

    )

    expect_equal(

        summary$n_partially_compared,

        1

    )

    expect_equal(

        summary$n_unavailable,

        1

    )

    expect_equal(

        summary$n_failed,

        1

    )

    expect_equal(

        summary$model_coverage,

        0.5

    )

})