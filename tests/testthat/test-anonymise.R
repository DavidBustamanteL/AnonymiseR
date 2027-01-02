#### 1. Test Data ####

anonymise_test_data = function() {

    data.frame(

        id = 1:100,

        age = rep(
            20:39,
            5
        ),

        income = seq(
            20000.5,
            60000.5,
            length.out = 100
        ),

        height = seq(
            150.1,
            190.1,
            length.out = 100
        ),

        children = rep(
            0:4,
            20
        ),

        gender = factor(
            rep(
                c("A", "B"),
                50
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

        employed = rep(
            c(TRUE, FALSE),
            50
        ),

        country = factor(
            rep(
                c("Germany", "France"),
                50
            )
        ),

        year = rep(
            2020:2024,
            20
        )
    )
}


#### 2. Supported Public Arguments ####

###### 2.1. Generation Strategies ####

test_that("Supported generation strategies are defined", {

    expect_identical(

        .anon_supported_methods(),

        c(
            "auto",
            "independent",
            "conditional",
            "copula"
        )
    )

})


###### 2.2. Dataset Structures ####

test_that("Supported dataset structures are defined", {

    expect_identical(

        .anon_supported_structures(),

        c(
            "auto",
            "cross_sectional",
            "panel",
            "grouped",
            "hierarchical"
        )
    )

})


###### 2.3. Missing-Value Strategies ####

test_that("Supported missing-value strategies are defined", {

    expect_identical(

        .anon_supported_missing(),

        c(
            "preserve",
            "model",
            "complete"
        )
    )

})


###### 2.4. Privacy Frameworks ####

test_that("Supported privacy frameworks are defined", {

    expect_identical(

        .anon_supported_privacy(),

        c(
            "standard",
            "differential"
        )
    )

})


#### 3. Public Function Availability ####

test_that("The public anonymise function is available", {

    expect_true(
        is.function(anonymise)
    )

    expect_identical(

        anonymise,

        AnonymiseR::anonymise
    )

})


test_that("The public function has the expected arguments", {

    expect_identical(

        names(formals(anonymise)),

        c(
            "data",
            "n",
            "variables",
            "preserve",
            "exclude",
            "transform",
            "types",
            "methods",
            "method",
            "structure",
            "missing",
            "constraints",
            "privacy",
            "epsilon",
            "delta",
            "seed",
            "warn",
            "generate",
            "compositions",
            "totals",
            "missing_method",
            "missing_predictors",
            "constraint_rules",
            "constraint_config",
            "assess_utility",
            "utility_variables",
            "utility_weights",
            "utility_allow_partial",
            "utility_models",
            "utility_analytical_config",
            "assess_privacy",
            "quasi_identifiers",
            "sensitive",
            "privacy_record_config",
            "privacy_identity_config",
            "privacy_config"
        )
    )

})


#### 4. Basic Public Function Behaviour ####

test_that("Anonymise returns the expected S3 class", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    expect_s3_class(

        result,

        "anonymiser"
    )

    expect_true(
        is.list(result)
    )

})


test_that("The result contains the expected components", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    expect_identical(

        names(result),

        c(
            "data",
            "specification",
            "selection",
            "types",
            "generation",
            "utility",
            "privacy",
            "warnings",
            "metadata",
            "version"
        )
    )

})


test_that("Valid result objects pass internal validation", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    expect_true(

        .anon_validate_anonymiser(
            result
        )
    )

    expect_true(

        .anon_validate_planned_result(
            result
        )
    )

})


#### 5. Default Arguments ####

test_that("Default arguments are correctly resolved", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    expect_identical(
        result$specification$n,
        100L
    )

    expect_identical(
        result$specification$method,
        "auto"
    )

    expect_identical(
        result$specification$structure,
        "auto"
    )

    expect_identical(
        result$specification$missing,
        "preserve"
    )

    expect_identical(
        result$specification$privacy,
        "standard"
    )

    expect_null(
        result$specification$seed
    )

    expect_null(
        result$specification$epsilon
    )

    expect_null(
        result$specification$delta
    )

    expect_null(
        result$specification$constraints
    )

})


#### 6. Sample Size ####

test_that("Smaller sample sizes are retained", {

    result = anonymise(

        data = anonymise_test_data(),

        n = 25,

        warn = FALSE
    )

    expect_identical(
        result$specification$n,
        25L
    )

    expect_identical(
        result$metadata$n_requested,
        25L
    )

    expect_identical(
        result$generation$n_requested,
        25L
    )

})


test_that("Larger sample sizes are retained", {

    result = anonymise(

        data = anonymise_test_data(),

        n = 1000,

        warn = FALSE
    )

    expect_identical(
        result$specification$n,
        1000L
    )

    expect_identical(
        result$metadata$n_requested,
        1000L
    )

})


test_that("Invalid sample sizes are rejected", {

    for (
        value in list(
            0,
            -10,
            1.5,
            NA,
            Inf,
            "100"
        )
    ) {

        expect_error(

            anonymise(

                data = anonymise_test_data(),

                n = value,

                warn = FALSE
            ),

            "ANON-S310"
        )

    }

})


#### 7. Random Seed ####

test_that("Random seeds are retained in the specification", {

    result = anonymise(

        data = anonymise_test_data(),

        seed = 123,

        warn = FALSE
    )

    expect_identical(
        result$specification$seed,
        123L
    )

})


test_that("Invalid random seeds are rejected", {

    expect_error(

        anonymise(

            data = anonymise_test_data(),

            seed = -1,

            warn = FALSE
        ),

        "ANON-S311"
    )

})


#### 8. Global Generation Strategy ####

test_that("Recognised generation strategies are retained", {

    for (method in .anon_supported_methods()) {

        result = anonymise(

            data = anonymise_test_data(),

            method = method,

            warn = FALSE
        )

        expect_identical(

            result$specification$method,

            method
        )

        expect_identical(

            result$generation$method,

            method
        )

        expect_false(
            result$generation$performed
        )

    }

})


test_that("Unknown generation strategies are rejected", {

    expect_error(

        anonymise(

            data = anonymise_test_data(),

            method = "invalid",

            warn = FALSE
        ),

        "ANON-S312"
    )

})


#### 9. Dataset Structure ####

test_that("Cross-sectional structure can be specified", {

    result = anonymise(

        data = anonymise_test_data(),

        structure = "cross_sectional",

        warn = FALSE
    )

    expect_identical(

        result$specification$structure,

        "cross_sectional"
    )

})


test_that("Invalid dataset structures are rejected", {

    expect_error(

        anonymise(

            data = anonymise_test_data(),

            structure = "invalid",

            warn = FALSE
        ),

        "ANON-S312"
    )

})


test_that("Unimplemented dataset structures produce errors", {

    for (
        value in c(
            "panel",
            "grouped",
            "hierarchical"
        )
    ) {

        expect_error(

            anonymise(

                data = anonymise_test_data(),

                structure = value,

                warn = FALSE
            ),

            "ANON-G013"
        )

    }

})


#### 10. Missing-Value Strategies ####

test_that("The default missingness strategy is retained", {

    result = anonymise(

        data = anonymise_test_data(),

        missing = "preserve",

        warn = FALSE
    )

    expect_identical(

        result$specification$missing,

        "preserve"
    )

})


test_that("Unknown missingness strategies are rejected", {

    expect_error(

        anonymise(

            data = anonymise_test_data(),

            missing = "invalid",

            warn = FALSE
        ),

        "ANON-S312"
    )

})


test_that("Unimplemented missingness strategies produce errors", {

    for (
        value in c(
            "model",
            "complete"
        )
    ) {

        expect_error(

            anonymise(

                data = anonymise_test_data(),

                missing = value,

                warn = FALSE
            ),

            "ANON-G013"
        )

    }

})


#### 11. Constraint Specifications ####

test_that("NULL constraints are accepted", {

    expect_null(

        .anon_validate_constraints(NULL)
    )

})


test_that("List constraints are structurally accepted", {

    constraints = list(

        list(
            variable = "age",
            minimum = 18
        )
    )

    expect_identical(

        .anon_validate_constraints(
            constraints
        ),

        constraints
    )

})


test_that("Invalid constraint specifications are rejected", {

    for (
        value in list(
            1,
            TRUE,
            "age > 18",
            data.frame(x = 1)
        )
    ) {

        expect_error(

            .anon_validate_constraints(
                value
            ),

            "ANON-C501"
        )

    }

})


test_that("Invalid public constraint specifications produce errors", {

    expect_error(

        anonymise(

            data = anonymise_test_data(),

            constraints = list(

                list(
                    variable = "age",
                    minimum = 18
                )
            ),

            warn = FALSE
        ),

        "ANON-G013"
    )

})


test_that("Empty constraint lists are accepted", {

    result = anonymise(

        data = anonymise_test_data(),

        constraints = list(),

        warn = FALSE
    )

    expect_identical(

        result$specification$constraints,

        list()
    )

})


test_that("Valid structural constraints are accepted during planning", {

    result = anonymise(

        data = anonymise_test_data(),

        constraints = list(

            age = list(

                min = 18,

                max = 100

            )

        ),

        generate = FALSE,

        warn = FALSE

    )

    expect_null(

        result$data

    )

    expect_identical(

        result$specification$constraints$age$min,

        18

    )

    expect_identical(

        result$specification$constraints$age$max,

        100

    )

})


#### 12. Differential Privacy Arguments ####

test_that("Standard privacy does not require privacy parameters", {

    result = .anon_validate_dp_arguments(

        privacy = "standard"
    )

    expect_null(
        result$epsilon
    )

    expect_null(
        result$delta
    )

})


test_that("Standard privacy rejects differential privacy parameters", {

    expect_error(

        anonymise(

            data = anonymise_test_data(),

            epsilon = 1,

            warn = FALSE
        ),

        "ANON-D701"
    )

    expect_error(

        anonymise(

            data = anonymise_test_data(),

            delta = 0.00001,

            warn = FALSE
        ),

        "ANON-D701"
    )

})


test_that("Differential privacy requires epsilon", {

    expect_error(

        .anon_validate_dp_arguments(

            privacy = "differential"
        ),

        "ANON-D702"
    )

})


test_that("Valid differential privacy parameters are accepted structurally", {

    result = .anon_validate_dp_arguments(

        privacy = "differential",

        epsilon = 1,

        delta = 0.00001
    )

    expect_equal(
        result$epsilon,
        1
    )

    expect_equal(
        result$delta,
        0.00001
    )

})


test_that("NULL delta defaults to zero", {

    result = .anon_validate_dp_arguments(

        privacy = "differential",

        epsilon = 1
    )

    expect_equal(
        result$delta,
        0
    )

})


test_that("Zero epsilon is rejected", {

    expect_error(

        .anon_validate_dp_arguments(

            privacy = "differential",

            epsilon = 0
        ),

        "ANON-D702"
    )

})


test_that("Invalid epsilon values are rejected", {

    for (
        value in list(
            -1,
            Inf,
            NA,
            "1",
            TRUE
        )
    ) {

        expect_error(

            .anon_validate_dp_arguments(

                privacy = "differential",

                epsilon = value
            ),

            "ANON-S314"
        )

    }

})


test_that("Invalid delta values are rejected", {

    for (
        value in list(
            -0.1,
            1,
            1.1,
            Inf,
            NA,
            "0.1"
        )
    ) {

        expect_error(

            .anon_validate_dp_arguments(

                privacy = "differential",

                epsilon = 1,

                delta = value
            ),

            "ANON-S315"
        )

    }

})


test_that("Unimplemented differential privacy cannot be requested", {

    expect_error(

        anonymise(

            data = anonymise_test_data(),

            privacy = "differential",

            epsilon = 1,

            delta = 0.00001,

            warn = FALSE
        ),

        "ANON-G013"
    )

})


test_that("Unknown privacy frameworks are rejected", {

    expect_error(

        anonymise(

            data = anonymise_test_data(),

            privacy = "invalid",

            warn = FALSE
        ),

        "ANON-S312"
    )

})


#### 13. Variable Selection Integration ####

test_that("All variables are selected by default", {

    data = anonymise_test_data()

    result = anonymise(

        data = data,

        warn = FALSE
    )

    expect_identical(

        result$selection$anonymise,

        names(data)
    )

    expect_length(
        result$selection$preserve,
        0
    )

    expect_true(

        result$metadata$fully_synthetic_requested
    )

})


test_that("Explicit preservation is correctly integrated", {

    data = anonymise_test_data()

    result = anonymise(

        data = data,

        preserve = c(
            "country",
            "year"
        ),

        warn = FALSE
    )

    expect_identical(

        result$selection$preserve,

        c(
            "country",
            "year"
        )
    )

    expect_identical(

        result$selection$anonymise,

        setdiff(
            names(data),
            c("country", "year")
        )
    )

    expect_false(

        result$metadata$fully_synthetic_requested
    )

    expect_true(

        result$metadata$original_values_requested
    )

})


test_that("Implicit preservation is correctly integrated", {

    result = anonymise(

        data = anonymise_test_data(),

        variables = "income",

        warn = FALSE
    )

    expect_identical(

        result$selection$anonymise,

        "income"
    )

    expect_length(

        result$selection$implicit_preserve,

        9
    )

    expect_true(

        "ANON-P103" %in%
            result$privacy$table$code
    )

})


test_that("Variable exclusion is correctly integrated", {

    result = anonymise(

        data = anonymise_test_data(),

        exclude = "id",

        warn = FALSE
    )

    expect_identical(

        result$selection$exclude,

        "id"
    )

    expect_equal(

        result$metadata$p_requested,

        9
    )

    expect_false(

        "id" %in%
            result$metadata$output_variables
    )

})


test_that("Transformations are retained as specifications", {

    result = anonymise(

        data = anonymise_test_data(),

        transform = list(

            id = "synthetic_id"
        ),

        warn = FALSE
    )

    expect_identical(

        result$selection$transform,

        "id"
    )

    expect_identical(

        result$specification$transformations$id$method,

        "synthetic_id"
    )

    expect_true(

        "ANON-P112" %in%
            result$privacy$table$code
    )

    expect_false(

        result$metadata$fully_synthetic_requested
    )

})


test_that("Conflicting selections remain prohibited", {

    expect_error(

        anonymise(

            data = anonymise_test_data(),

            variables = "income",

            preserve = "income",

            warn = FALSE
        ),

        "ANON-S324"
    )

})


#### 14. Statistical Type Integration ####

test_that("Automatic statistical types are retained", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    expect_identical(

        result$types$details$id$type,

        "identifier"
    )

    expect_identical(

        result$types$details$income$type,

        "continuous"
    )

    expect_identical(

        result$types$details$children$type,

        "count"
    )

})


test_that("Manual statistical types are applied", {

    result = anonymise(

        data = anonymise_test_data(),

        types = list(

            age = "continuous",

            children = "ordinal"
        ),

        warn = FALSE
    )

    expect_identical(

        result$types$details$age$type,

        "continuous"
    )

    expect_identical(

        result$types$details$children$type,

        "ordinal"
    )

    expect_equal(

        result$types$summary$manual,

        2
    )

    expect_identical(

        result$specification$types$age,

        "continuous"
    )

})


test_that("Invalid statistical overrides remain prohibited", {

    expect_error(

        anonymise(

            data = anonymise_test_data(),

            types = list(

                income = "invalid"
            ),

            warn = FALSE
        ),

        "ANON-T801"
    )

})


#### 15. Variable-Specific Generation Methods ####

test_that("Variable-specific generation methods are retained", {

    result = anonymise(

        data = anonymise_test_data(),

        methods = list(

            income = "lognormal",

            height = "normal"
        ),

        warn = FALSE
    )

    expect_identical(

        result$specification$methods$income$method,

        "lognormal"
    )

    expect_identical(

        result$specification$methods$height$method,

        "normal"
    )

})


test_that("Generation method arguments are retained", {

    result = anonymise(

        data = anonymise_test_data(),

        methods = list(

            gender = list(

                method = "dirichlet",

                alpha = 1
            )
        ),

        warn = FALSE
    )

    expect_equal(

        result$specification$methods$gender$arguments$alpha,

        1
    )

})


#### 16. Generation Status ####

test_that("Synthetic generation is explicitly marked as unavailable", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    expect_identical(

        result$generation$status,

        "not_implemented"
    )

    expect_false(

        result$generation$performed
    )

    expect_identical(

        result$generation$n_generated,

        0L
    )

    expect_null(

        result$generation$models
    )

    expect_null(

        result$generation$diagnostics
    )

})


test_that("Original records are not returned as synthetic records", {

    result = anonymise(

        data = anonymise_test_data(),

        preserve = "country",

        warn = FALSE
    )

    expect_null(

        result$data
    )

    expect_false(

        result$metadata$generation_performed
    )

    expect_identical(

        result$metadata$n_generated,

        0L
    )

    expect_identical(

        result$metadata$p_generated,

        0L
    )

})


#### 17. Utility Assessment Status ####

test_that("Utility assessment remains incomplete", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    expect_identical(

        result$utility$status,

        "not_assessed"
    )

    expect_false(

        result$utility$assessment_complete
    )

    expect_null(

        result$utility$univariate
    )

    expect_null(

        result$utility$multivariate
    )

    expect_null(

        result$utility$overall
    )

})


#### 18. Privacy Assessment Integration ####

test_that("Preliminary privacy assessment is correctly integrated", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    expect_s3_class(

        result$privacy,

        "anonymiser_privacy_assessment"
    )

    expect_false(

        result$privacy$assessment_complete
    )

    expect_identical(

        result$privacy$assessment,

        "preliminary"
    )

})


test_that("Preserved direct identifier candidates block export", {

    data = anonymise_test_data()

    data$email = paste0(

        "person",

        seq_len(nrow(data)),

        "@example.invalid"
    )

    result = anonymise(

        data = data,

        preserve = "email",

        warn = FALSE
    )

    expect_identical(

        result$privacy$export_status,

        "BLOCKED"
    )

    expect_false(

        result$metadata$export_eligible
    )

    expect_true(

        "ANON-P101" %in%
            result$privacy$table$code
    )

})


test_that("Absence of warnings does not permit export", {

    data = data.frame(

        height = c(
            150.2,
            162.8,
            171.3,
            182.4
        )
    )

    result = anonymise(

        data = data,

        warn = FALSE
    )

    expect_length(

        result$warnings,

        0
    )

    expect_identical(

        result$privacy$export_status,

        "NOT_ASSESSED"
    )

    expect_false(

        result$metadata$export_eligible
    )

})


#### 19. Warning Integration ####

test_that("Warning suppression preserves diagnostics", {

    expect_silent(
        {
            result = anonymise(

                data = anonymise_test_data(),

                preserve = "id",

                warn = FALSE
            )
        }
    )

    expect_true(

        length(result$warnings) > 0L
    )

    expect_true(

        "ANON-P105" %in%
            result$privacy$table$code
    )

})


test_that("Public warnings are emitted without duplication", {

    data = data.frame(

        income = c(
            1.2,
            2.5,
            3.7
        ),

        country = factor(
            c("A", "B", "C")
        )
    )

    captured = character(0)

    result = withCallingHandlers(

        anonymise(

            data = data,

            variables = "income",

            warn = TRUE
        ),

        anonymiser_warning = function(w) {

            captured <<- c(
                captured,
                w$code
            )

            invokeRestart(
                "muffleWarning"
            )
        }
    )

    expected = c(
        "ANON-P103",
        "ANON-P111"
    )

    expect_identical(
        captured,
        expected
    )

    expect_length(
        result$warnings,
        2
    )

    expect_equal(
        anyDuplicated(captured),
        0
    )

    stored_codes = vapply(
        result$warnings,
        function(x) x$code,
        character(1)
    )

    expect_identical(
        captured,
        stored_codes
    )

    expect_identical(
        result$warnings,
        result$privacy$warnings
    )

})


test_that("Result warnings match privacy assessment warnings", {

    result = anonymise(

        data = anonymise_test_data(),

        preserve = "id",

        warn = FALSE
    )

    expect_identical(

        result$warnings,

        result$privacy$warnings
    )

})


test_that("Invalid warning controls are rejected", {

    expect_error(

        anonymise(

            data = anonymise_test_data(),

            warn = "FALSE"
        ),

        "ANON-S313"
    )

})


#### 20. Processing Metadata ####

test_that("Processing metadata correctly describe the original dimensions", {

    result = anonymise(

        data = anonymise_test_data(),

        n = 25,

        warn = FALSE
    )

    expect_equal(

        result$metadata$n_original,

        100
    )

    expect_equal(

        result$metadata$p_original,

        10
    )

    expect_equal(

        result$metadata$n_requested,

        25
    )

    expect_equal(

        result$metadata$p_requested,

        10
    )

})


test_that("Processing status is explicitly planned", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    expect_identical(

        result$metadata$status,

        "planned"
    )

    expect_false(

        result$metadata$generation_performed
    )

    expect_false(

        result$metadata$privacy_assessment_complete
    )

    expect_false(

        result$metadata$utility_assessment_complete
    )

    expect_false(

        result$metadata$export_eligible
    )

})


test_that("Package version metadata are retained", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    expect_identical(

        result$version,

        as.character(
            utils::packageVersion(
                "AnonymiseR"
            )
        )
    )

})


#### 21. Result Object Validation ####

test_that("Malformed result objects are rejected", {

    expect_error(

        .anon_validate_anonymiser(
            list()
        ),

        "ANON-G014"
    )

})


test_that("Missing result components are rejected", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    result$privacy = NULL

    expect_error(

        .anon_validate_anonymiser(
            result
        ),

        "ANON-G014"
    )

})


test_that("Invalid result components are rejected", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    result$selection = "invalid"

    expect_error(

        .anon_validate_anonymiser(
            result
        ),

        "ANON-G014"
    )

})


test_that("Invalid version metadata are rejected", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    result$version = NA_character_

    expect_error(

        .anon_validate_anonymiser(
            result
        ),

        "ANON-G014"
    )

})


#### 22. Planned Result Integrity ####

test_that("Planned results cannot contain data records", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    result$data = data.frame(
        x = 1:10
    )

    expect_error(

        .anon_validate_planned_result(
            result
        ),

        "ANON-G015"
    )

})


test_that("Planned results cannot indicate completed generation", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    result$generation$performed = TRUE

    expect_error(

        .anon_validate_planned_result(
            result
        ),

        "ANON-G015"
    )

})


test_that("Planned results cannot be export eligible", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    result$metadata$export_eligible = TRUE

    expect_error(

        .anon_validate_planned_result(
            result
        ),

        "ANON-G015"
    )

})


test_that("Planned results cannot contain completed privacy assessments", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    result$privacy$assessment_complete = TRUE

    expect_error(

        .anon_validate_planned_result(
            result
        ),

        "ANON-G015"
    )

})


test_that("Planned results cannot contain completed utility assessments", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    result$utility$assessment_complete = TRUE

    expect_error(

        .anon_validate_planned_result(
            result
        ),

        "ANON-G015"
    )

})


#### 23. Input Integrity ####

test_that("The public function does not modify the original data", {

    data = anonymise_test_data()

    original = data

    anonymise(

        data = data,

        preserve = "country",

        exclude = "id",

        warn = FALSE
    )

    expect_identical(

        data,

        original
    )

})


test_that("Planning does not alter the random seed", {

    set.seed(123)

    original_seed = .Random.seed

    anonymise(

        data = anonymise_test_data(),

        seed = 456,

        warn = FALSE
    )

    expect_identical(

        .Random.seed,

        original_seed
    )

})


test_that("Planning does not create an original-data component", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    expect_false(

        "original_data" %in%
            names(result)
    )

    expect_false(

        "original_data" %in%
            names(result$metadata)
    )

    expect_null(

        result$data
    )

})


test_that("Datasets with missing values remain valid", {

    data = anonymise_test_data()

    data$income[1:10] = NA_real_

    result = anonymise(

        data = data,

        warn = FALSE
    )

    expect_equal(

        result$types$details$income$
            characteristics$n_missing,

        10
    )

    expect_equal(

        result$metadata$n_original,

        100
    )

})


test_that("Non-standard variable names remain supported", {

    data = data.frame(

        "Annual Income" = c(
            1.2,
            2.5,
            3.7
        ),

        check.names = FALSE
    )

    result = anonymise(

        data = data,

        warn = FALSE
    )

    expect_identical(

        result$metadata$output_variables,

        "Annual Income"
    )

    expect_identical(

        result$types$types$variable,

        "Annual Income"
    )

})


#### 24. Complete Pipeline Integration ####

test_that("The complete public pipeline integrates all existing stages", {

    data = anonymise_test_data()

    result = anonymise(

        data = data,

        n = 250,

        preserve = c(
            "country",
            "year"
        ),

        transform = list(

            id = "synthetic_id"
        ),

        types = list(

            age = "continuous"
        ),

        methods = list(

            income = "lognormal",

            height = "normal",

            children = "poisson"
        ),

        method = "conditional",

        structure = "cross_sectional",

        missing = "preserve",

        privacy = "standard",

        seed = 123,

        warn = FALSE
    )

    expect_s3_class(

        result,

        "anonymiser"
    )

    expect_equal(

        result$metadata$n_requested,

        250
    )

    expect_equal(

        result$metadata$p_requested,

        10
    )

    expect_identical(

        result$selection$preserve,

        c("country", "year")
    )

    expect_identical(

        result$selection$transform,

        "id"
    )

    expect_identical(

        result$types$details$age$type,

        "continuous"
    )

    expect_identical(

        result$specification$method,

        "conditional"
    )

    expect_identical(

        result$specification$methods$income$method,

        "lognormal"
    )

    expect_identical(

        result$specification$seed,

        123L
    )

    expect_true(

        "ANON-P112" %in%
            result$privacy$table$code
    )

    expect_false(

        result$generation$performed
    )

    expect_false(

        result$metadata$export_eligible
    )

    expect_null(

        result$data
    )

    expect_true(

        .anon_validate_planned_result(
            result
        )
    )

})


#### 25. Statistical Profiling Integration ####

test_that("Statistical profiling availability is recorded", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    expect_true(

        result$generation$profiling$available
    )

    expect_true(

        result$generation$profiling$local_only
    )

})


test_that("Public planning does not imply completed statistical profiling", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    expect_false(

        result$generation$profiling$performed
    )

    expect_identical(

        result$generation$profiling$status,

        "not_performed"
    )

})


test_that("Public planning does not retain detailed empirical profiles", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    expect_false(

        "profiles" %in% names(result)
    )

    expect_false(

        "profiles" %in% names(
            result$generation
        )
    )

    expect_null(

        result$data
    )

})


#### 26. Distribution Diagnostic Integration ####

test_that("Distribution diagnostic availability is recorded", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    expect_true(

        result$generation$
            distribution_diagnostics$available
    )

    expect_true(

        result$generation$
            distribution_diagnostics$local_only
    )

})


test_that("Public planning does not imply completed distribution diagnostics", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    expect_false(

        result$generation$
            distribution_diagnostics$performed
    )

    expect_identical(

        result$generation$
            distribution_diagnostics$status,

        "not_performed"
    )

})


test_that("Public planning does not imply fitted or selected distributions", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    expect_false(

        result$generation$
            distribution_diagnostics$model_selected
    )

    expect_false(

        result$generation$
            distribution_diagnostics$distribution_fitted
    )

    expect_null(
        result$generation$models
    )

})


test_that("Public results do not automatically retain distribution assessments", {

    result = anonymise(

        data = anonymise_test_data(),

        warn = FALSE
    )

    expect_false(

        "distribution_assessment" %in%

            names(result)
    )

    expect_null(
        result$data
    )

})


#### 27. Missingness Profiling Integration ####

test_that("Missingness profiling availability is recorded", {

    result = anonymise(
        data = anonymise_test_data(),
        warn = FALSE
    )

    expect_true(
        result$generation$missingness$available
    )

    expect_true(
        result$generation$missingness$local_only
    )

})


test_that("Public planning does not imply completed missingness profiling", {

    result = anonymise(
        data = anonymise_test_data(),
        warn = FALSE
    )

    expect_false(
        result$generation$missingness$performed
    )

    expect_identical(
        result$generation$missingness$status,
        "not_performed"
    )

})


test_that("Requested missingness strategy is retained", {

    result = anonymise(
        data = anonymise_test_data(),
        missing = "preserve",
        warn = FALSE
    )

    expect_identical(
        result$generation$missingness$strategy,
        "preserve"
    )

})


test_that("Public planning does not imply fitted missingness models", {

    result = anonymise(
        data = anonymise_test_data(),
        warn = FALSE
    )

    expect_false(
        result$generation$missingness$mechanism_identified
    )

    expect_false(
        result$generation$missingness$model_fitted
    )

    expect_false(
        result$generation$missingness$missingness_generated
    )

})


test_that("Public results do not automatically retain missingness profiles", {

    result = anonymise(
        data = anonymise_test_data(),
        warn = FALSE
    )

    expect_false(
        "missingness_profile" %in% names(result)
    )

    expect_null(result$data)

})


#### 28. Multivariate Dependence Profiling Integration ####

test_that("Dependence profiling is available in generation metadata", {

    result = anonymise(
        data = anonymise_test_data(),
        warn = FALSE
    )

    expect_true(
        is.list(
            result$generation$dependence
        )
    )

    expect_true(
        result$generation$dependence$available
    )

    expect_false(
        result$generation$dependence$performed
    )

    expect_identical(
        result$generation$dependence$status,
        "not_performed"
    )

    expect_true(
        result$generation$dependence$local_only
    )

    expect_false(
        result$generation$dependence$model_fitted
    )

    expect_false(
        result$generation$dependence$dependence_preserved
    )
})


#### 29. Distribution Model Fitting Integration ####

test_that("Model fitting is available in generation metadata", {

    result = anonymise(
        data = anonymise_test_data(),
        warn = FALSE
    )

    expect_true(
        is.list(
            result$generation$model_fitting
        )
    )

    expect_true(
        result$generation$model_fitting$available
    )

    expect_false(
        result$generation$model_fitting$performed
    )

    expect_identical(
        result$generation$model_fitting$status,
        "not_performed"
    )

    expect_true(
        result$generation$model_fitting$local_only
    )

    expect_identical(
        result$generation$model_fitting$criterion,
        "AIC"
    )

    expect_false(
        result$generation$model_fitting$
            distributions_fitted
    )

    expect_false(
        result$generation$model_fitting$
            models_selected
    )
})

#### 30. Univariate Synthetic Generation Integration ####

test_that("Univariate generation is available in generation metadata", {

    result = anonymise(
        data = anonymise_test_data(),
        warn = FALSE
    )

    expect_true(
        is.list(
            result$generation$univariate
        )
    )

    expect_true(
        result$generation$univariate$available
    )

    expect_false(
        result$generation$univariate$performed
    )

    expect_identical(
        result$generation$univariate$status,
        "not_performed"
    )

    expect_true(
        result$generation$univariate$local_only
    )

    expect_false(
        result$generation$univariate$
            observations_generated
    )

    expect_false(
        result$generation$univariate$
            dependence_preserved
    )

    expect_false(
        result$generation$univariate$
            missingness_generated
    )

    expect_false(
        result$generation$univariate$
            constraints_enforced
    )
})


#### 31. Bayesian Categorical Generation Integration ####

test_that("Categorical generation is available in generation metadata", {

    result = anonymise(
        data = anonymise_test_data(),
        warn = FALSE
    )

    expect_true(
        is.list(
            result$generation$categorical
        )
    )

    expect_true(
        result$generation$categorical$available
    )

    expect_false(
        result$generation$categorical$performed
    )

    expect_identical(
        result$generation$categorical$status,
        "not_performed"
    )

    expect_true(
        result$generation$categorical$local_only
    )

    expect_identical(
        result$generation$categorical$method,
        "dirichlet_categorical"
    )

    expect_false(
        result$generation$categorical$prior_specified
    )

    expect_false(
        result$generation$categorical$posterior_estimated
    )

    expect_false(
        result$generation$categorical$observations_generated
    )
})


#### 32. Compositional Generation Integration ####

test_that("Compositional generation is available in generation metadata", {

    result = anonymise(
        data = anonymise_test_data(),
        warn = FALSE
    )

    expect_true(
        is.list(
            result$generation$compositional
        )
    )

    expect_true(
        result$generation$compositional$available
    )

    expect_false(
        result$generation$compositional$performed
    )

    expect_identical(
        result$generation$compositional$status,
        "not_performed"
    )

    expect_true(
        result$generation$compositional$local_only
    )

    expect_identical(
        result$generation$compositional$method,
        "dirichlet"
    )

    expect_false(
        result$generation$compositional$groups_specified
    )

    expect_false(
        result$generation$compositional$model_fitted
    )

    expect_false(
        result$generation$compositional$observations_generated
    )

    expect_false(
        result$generation$compositional$
            composition_totals_preserved
    )
})


#### 33. Multivariate Synthetic Generation Integration ####

test_that("Multivariate generation is available in generation metadata", {

    result = anonymise(
        data = anonymise_test_data(),
        warn = FALSE
    )

    expect_true(
        is.list(
            result$generation$multivariate
        )
    )

    expect_true(
        result$generation$multivariate$available
    )

    expect_false(
        result$generation$multivariate$performed
    )

    expect_identical(
        result$generation$multivariate$status,
        "not_performed"
    )

    expect_true(
        result$generation$multivariate$local_only
    )

    expect_identical(
        result$generation$multivariate$method,
        "gaussian_copula"
    )

    expect_false(
        result$generation$multivariate$copula_fitted
    )

    expect_false(
        result$generation$multivariate$
            observations_generated
    )

    expect_false(
        result$generation$multivariate$
            dependence_modelled
    )

    expect_false(
        result$generation$multivariate$
            dependence_preservation_assessed
    )
})


#### 34. Complete Multivariate Generation Integration ####

test_that("Complete multivariate generation capabilities are registered", {

    result = anonymise(
        data = anonymise_test_data(),
        warn = FALSE
    )

    expect_true(
        result$generation$multivariate$
            conditional_nominal_available
    )

    expect_false(
        result$generation$multivariate$
            conditional_nominal_performed
    )

    expect_true(
        result$generation$multivariate$
            compositional_integration_available
    )

    expect_false(
        result$generation$multivariate$
            compositional_integration_performed
    )

    expect_true(
        result$generation$multivariate$
            dependence_diagnostics_available
    )
})

#### 35. Constraint Enforcement Integration ####

test_that("Constraint enforcement is available in generation metadata", {

    result = anonymise(
        data = anonymise_test_data(),
        warn = FALSE
    )

    expect_true(
        is.list(
            result$generation$constraints
        )
    )

    expect_true(
        result$generation$constraints$available
    )

    expect_false(
        result$generation$constraints$performed
    )

    expect_identical(
        result$generation$constraints$status,
        "not_performed"
    )

    expect_true(
        result$generation$constraints$local_only
    )

    expect_false(
        result$generation$constraints$
            constraints_validated
    )

    expect_false(
        result$generation$constraints$
            violations_assessed
    )

    expect_false(
        result$generation$constraints$
            deterministic_repair_performed
    )

    expect_false(
        result$generation$constraints$
            rejection_performed
    )

    expect_false(
        result$generation$constraints$
            regeneration_performed
    )

    expect_false(
        result$generation$constraints$
            constraints_satisfied
    )
})


#### 36. Synthetic Missingness Generation Metadata ####

test_that("Public generation metadata includes synthetic missingness generation", {

    data = data.frame(

        age =
            rep(18:67, 2),

        income =
            seq(
                from = 10000,
                to = 100000,
                length.out = 100
            )
    )

    data$income[1:10] = NA

    result =
        anonymise(
            data = data,
            n = 50,
            warn = FALSE
        )

    metadata =
        result$generation$missing_generation

    expect_true(
        is.list(metadata)
    )

    expect_true(
        metadata$available
    )

    expect_false(
        metadata$performed
    )

    expect_identical(
        metadata$status,
        "not_performed"
    )

    expect_true(
        metadata$local_only
    )

    expect_true(
        metadata$independent_available
    )

    expect_true(
        metadata$joint_available
    )

    expect_true(
        metadata$conditional_available
    )

    expect_false(
        metadata$model_fitted
    )

    expect_false(
        metadata$missingness_generated
    )

    expect_false(
        metadata$mechanism_identified
    )

    expect_false(
        metadata$utility_assessed
    )

    expect_false(
        metadata$constraints_reassessed
    )

    expect_null(
        metadata$diagnostics
    )
})


#### 37. Complete Missingness Generation Metadata ####

test_that("Public metadata includes complete missingness generation capabilities", {

    data = data.frame(

        age =
            rep(18:67, 2),

        income =
            seq(
                from = 10000,
                to = 100000,
                length.out = 100
            )
    )

    data$income[1:10] =
        NA

    result =

        anonymise(
            data = data,
            n = 50,
            warn = FALSE
        )

    metadata =
        result$generation$missing_generation

    expect_true(
        metadata$conditional_available
    )

    expect_true(
        metadata$composition_groups_available
    )

    expect_true(
        metadata$constraint_reassessment_available
    )

    expect_true(
        metadata$dependence_utility_available
    )

    expect_false(
        metadata$performed
    )

    expect_false(
        metadata$missingness_generated
    )

    expect_false(
        metadata$constraints_reassessed
    )

    expect_false(
        metadata$utility_assessed
    )

    expect_null(
        metadata$diagnostics
    )
})


#### 38. Statistical Utility Assessment Metadata ####

test_that("Public generation metadata includes statistical utility assessment", {

    data = data.frame(

        age =
            rep(18:67, 2),

        income =
            seq(
                from = 10000,
                to = 100000,
                length.out = 100
            )
    )

    result =

        anonymise(
            data = data,
            n = 50,
            warn = FALSE
        )

    metadata =
        result$generation$utility

    expect_true(
        is.list(metadata)
    )

    expect_true(
        metadata$available
    )

    expect_false(
        metadata$performed
    )

    expect_identical(
        metadata$status,
        "not_performed"
    )

    expect_true(
        metadata$local_only
    )

    expect_true(
        metadata$univariate_available
    )

    expect_true(
        metadata$distributional_available
    )

    expect_true(
        metadata$multivariate_available
    )

    expect_true(
        metadata$analytical_available
    )

    expect_false(
        metadata$univariate_assessed
    )

    expect_false(
        metadata$distributional_assessed
    )

    expect_false(
        metadata$multivariate_assessed
    )

    expect_false(
        metadata$analytical_assessed
    )

    expect_true(
        metadata$overall_score_available
    )

    expect_null(
        metadata$diagnostics
    )
})


#### 39. Distributional and Multivariate Utility Metadata ####

test_that("Public generation metadata supports complete statistical utility assessment", {

    data = data.frame(

        age =
            rep(18:67, 2),

        income =
            seq(
                from = 10000,
                to = 100000,
                length.out = 100
            )
    )

    result =

        anonymise(
            data = data,
            n = 50,
            warn = FALSE
        )

    metadata =
        result$generation$utility

    expect_true(
        metadata$univariate_available
    )

    expect_true(
        metadata$distributional_available
    )

    expect_true(
        metadata$multivariate_available
    )

    expect_true(
        metadata$overall_score_available
    )

    expect_true(
        metadata$analytical_available
    )

    expect_false(
        metadata$performed
    )

    expect_false(
        metadata$distributional_assessed
    )

    expect_false(
        metadata$multivariate_assessed
    )

    expect_null(
        metadata$diagnostics
    )
})


#### 40. Econometric Analytical Utility Metadata ####

test_that("Public utility metadata reflects EconR backend availability", {

    data = data.frame(

        age =
            rep(18:67, 2),

        income =
            seq(
                from = 10000,
                to = 100000,
                length.out = 100
            )
    )

    result =

        anonymise(
            data = data,
            n = 50,
            warn = FALSE
        )

    metadata =
        result$generation$utility

    expect_identical(
        metadata$analytical_available,
        .anon_utility_econr_available()
    )

    expect_false(
        metadata$analytical_assessed
    )

    expect_false(
        metadata$performed
    )

    expect_true(
        metadata$local_only
    )
})


#### 41. Record-Level Disclosure Metadata ####

test_that("Public generation metadata includes disclosure capabilities", {

    data = data.frame(
        age = rep(
            c(20, 30, 40, 50),
            each = 25
        ),
        income = rep(
            c(1000, 2000, 3000, 4000),
            times = 25
        )
    )

    result = anonymise(
        data = data,
        n = 50,
        seed = 123,
        warn = FALSE
    )

    disclosure =
        result$generation$disclosure

    expect_type(
        disclosure,
        "list"
    )

    expect_true(disclosure$available)

    expect_true(disclosure$local_only)

    expect_true(disclosure$record_level_available)

    expect_true(disclosure$exact_match_available)

    expect_true(disclosure$duplicate_detection_available)

    expect_true(disclosure$rare_match_available)

    expect_true(disclosure$distance_available)

    expect_true(disclosure$dcr_available)

    expect_true(disclosure$nndr_available)

    expect_true(disclosure$identity_available)

    expect_true(disclosure$attribute_available)

    expect_false(disclosure$performed)

    expect_false(disclosure$record_level_assessed)

    expect_identical(
        disclosure$status,
        "not_performed"
    )

    expect_null(
        disclosure$diagnostics
    )
})


#### 42. Identity and Attribute Disclosure Metadata ####

test_that("Public generation metadata includes identity and attribute disclosure capabilities", {

    data = data.frame(
        age = rep(
            c(20, 30, 40, 50),
            each = 25
        ),

        income = rep(
            c(1000, 2000, 3000, 4000),
            times = 25
        )
    )

    result = anonymise(
        data = data,
        n = 50,
        seed = 123,
        warn = FALSE
    )

    disclosure =
        result$generation$disclosure

    expect_true(disclosure$identity_available)

    expect_true(disclosure$attribute_available)

    expect_true(
        disclosure$equivalence_classes_available
    )

    expect_true(
        disclosure$k_anonymity_available
    )

    expect_true(
        disclosure$l_diversity_available
    )

    expect_true(
        disclosure$t_closeness_available
    )

    expect_true(
        disclosure$reference_linkage_available
    )

    expect_true(
        disclosure$attribute_concentration_available
    )

    expect_true(
        disclosure$preserved_disclosure_available
    )

    expect_false(disclosure$identity_assessed)

    expect_false(disclosure$attribute_assessed)

    expect_false(disclosure$performed)

    expect_null(disclosure$diagnostics)
})


#### 43. Integrated Privacy Assessment Metadata ####

test_that("Public generation metadata includes integrated privacy capabilities", {

    data = data.frame(
        age = rep(
            c(20, 30, 40, 50),
            each = 25
        ),

        income = rep(
            c(1000, 2000, 3000, 4000),
            times = 25
        )
    )

    result = anonymise(
        data = data,
        n = 50,
        seed = 123,
        warn = FALSE
    )

    disclosure =
        result$generation$disclosure

    expect_true(
        disclosure$
            integrated_assessment_available
    )

    expect_true(
        disclosure$
            identifier_overlap_available
    )

    expect_true(
        disclosure$
            preliminary_warning_integration_available
    )

    expect_true(
        disclosure$
            assessment_coverage_available
    )

    expect_true(
        disclosure$
            risk_classification_available
    )

    expect_true(
        disclosure$
            privacy_utility_tradeoff_available
    )

    expect_true(
        disclosure$
            release_recommendations_available
    )

    expect_false(
        disclosure$
            integrated_assessed
    )

    expect_false(
        disclosure$
            release_authorised
    )

    expect_false(
        disclosure$performed
    )

    expect_identical(
        disclosure$status,
        "not_performed"
    )

    expect_null(
        disclosure$diagnostics
    )
})


#### 44. Public Generation Integration ####

###### 44.1. Generation Test Data ####

public_generation_test_data = function() {

    data.frame(

        income = rep(
            seq(
                20000.5,
                50000.5,
                length.out = 60
            ),
            5
        ),

        height = rep(
            seq(
                150.1,
                190.1,
                length.out = 60
            ),
            5
        ),

        children = rep(
            0:4,
            60
        ),

        gender = factor(
            rep(
                c("A", "B"),
                150
            )
        ),

        employed = rep(
            c(TRUE, FALSE, TRUE),
            100
        )
    )
}


###### 44.2. Planning Compatibility ####

test_that("Planning remains available", {

    result = anonymise(
        data = public_generation_test_data(),
        generate = FALSE,
        warn = FALSE
    )

    expect_s3_class(
        result,
        "anonymiser"
    )

    expect_null(
        result$data
    )

    expect_false(
        result$generation$performed
    )

    expect_identical(
        result$metadata$status,
        "planned"
    )

    expect_true(
        .anon_validate_planned_result(result)
    )

})


###### 44.3. Independent Public Generation ####

test_that("Independent public generation produces synthetic data", {

    data = public_generation_test_data()

    result = anonymise(
        data = data,
        n = 150,
        method = "independent",
        generate = TRUE,
        seed = 123,
        warn = FALSE
    )

    expect_s3_class(
        result,
        "anonymiser"
    )

    expect_s3_class(
        result$data,
        "data.frame"
    )

    expect_equal(
        nrow(result$data),
        150
    )

    expect_identical(
        names(result$data),
        names(data)
    )

    expect_true(
        result$generation$performed
    )

    expect_identical(
        result$generation$status,
        "generated"
    )

    expect_identical(
        result$generation$actual_method,
        "independent"
    )

    expect_true(
        .anon_validate_generated_result(result)
    )

})


###### 44.4. Automatic Public Generation ####

test_that("Automatic generation selects the complete engine", {

    result = anonymise(
        data = public_generation_test_data(),
        n = 100,
        method = "auto",
        generate = TRUE,
        seed = 123,
        warn = FALSE
    )

    expect_identical(
        result$generation$requested_method,
        "auto"
    )

    expect_identical(
        result$generation$actual_method,
        "conditional"
    )

    expect_equal(
        nrow(result$data),
        100
    )

    expect_true(
        result$generation$performed
    )

})


###### 44.5. Generation Reproducibility ####

test_that("Public generation is reproducible", {

    data = public_generation_test_data()

    first = anonymise(
        data = data,
        n = 100,
        method = "independent",
        generate = TRUE,
        seed = 123,
        warn = FALSE
    )

    second = anonymise(
        data = data,
        n = 100,
        method = "independent",
        generate = TRUE,
        seed = 123,
        warn = FALSE
    )

    third = anonymise(
        data = data,
        n = 100,
        method = "independent",
        generate = TRUE,
        seed = 456,
        warn = FALSE
    )

    expect_identical(
        first$data,
        second$data
    )

    expect_false(
        identical(
            first$data,
            third$data
        )
    )

})


###### 44.6. Random Number Generator Preservation ####

test_that("Explicit generation seeds preserve the RNG state", {

    data = public_generation_test_data()

    set.seed(123)

    original_seed = .Random.seed

    result = anonymise(
        data = data,
        n = 100,
        method = "independent",
        generate = TRUE,
        seed = 456,
        warn = FALSE
    )

    expect_true(
        result$generation$performed
    )

    expect_identical(
        .Random.seed,
        original_seed
    )

})


###### 44.7. Original Data Preservation ####

test_that("Public generation does not modify original data", {

    data = public_generation_test_data()

    original = data

    anonymise(
        data = data,
        n = 100,
        method = "independent",
        generate = TRUE,
        seed = 123,
        warn = FALSE
    )

    expect_identical(
        data,
        original
    )

})


###### 44.8. Unavailable Integrations ####

test_that("Unimplemented execution options are not silently ignored", {

    data = public_generation_test_data()

    expect_error(

        anonymise(

            data = data,

            variables = "income",

            generate = TRUE,

            warn = FALSE

        ),

        "ANON-G013"

    )

    expect_error(

        anonymise(

            data = data,

            methods = list(income = "normal"),

            generate = TRUE,

            warn = FALSE

        ),

        "ANON-G013"

    )

    expect_error(

        anonymise(

            data = data,

            generate = "TRUE",

            warn = FALSE

        ),

        "ANON-S313"

    )

})


###### 44.9. Generation Privacy Safeguards ####

test_that("Public generation does not authorise external release", {

    result = anonymise(
        data = public_generation_test_data(),
        method = "independent",
        generate = TRUE,
        n = 100,
        seed = 123,
        warn = FALSE,
        assess_utility = FALSE
    )

    expect_false(
        result$metadata$export_eligible
    )

    expect_false(
        result$privacy$assessment_complete
    )

    expect_false(
        result$utility$assessment_complete
    )

    expect_null(
        result$generation$models
    )

    expect_false(
        result$generation$diagnostics$
            fitted_models_retained
    )

    expect_false(
        result$generation$diagnostics$
            original_records_retained
    )

})


###### 44.10. Compositional Generation ####

test_that("Public generation supports compositional groups", {

    set.seed(123)

    x = runif(
        300,
        min = 0.1,
        max = 0.9
    )

    data = data.frame(
        share_a = x,
        share_b = 1 - x
    )

    result = anonymise(
        data = data,

        n = 100,

        method = "independent",

        generate = TRUE,

        compositions = list(
            shares = c(
                "share_a",
                "share_b"
            )
        ),

        totals = 1,

        seed = 123,

        warn = FALSE
    )

    expect_equal(
        nrow(result$data),
        100
    )

    expect_true(
        all(result$data$share_a >= 0)
    )

    expect_true(
        all(result$data$share_b >= 0)
    )

    expect_equal(
        rowSums(result$data),
        rep(1, 100),
        tolerance = 1e-8
    )

})


###### 44.11. Public Generation Integration ####

test_that(
    "Public generation returns consistent execution diagnostics",
    {

        dat = data.frame(

            age = rep(20:49, each = 2),

            income = seq(
                20000,
                80000,
                length.out = 60
            )

        )

        original = dat

        result = anonymise(

            data = dat,

            n = 100,

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        execution = result$generation$diagnostics$execution

        expect_s3_class(
            result,
            "anonymiser"
        )

        expect_s3_class(
            result$data,
            "data.frame"
        )

        expect_equal(
            nrow(result$data),
            100
        )

        expect_identical(

            result$generation$status,

            "generated"

        )

        expect_identical(

            execution$status,

            "generated"

        )

        expect_true(execution$output_valid)

        expect_true(execution$output_complete)

        expect_equal(

            execution$n_returned,

            100

        )

        expect_equal(

            execution$variable_coverage,

            1

        )

        expect_false(

            execution$original_records_retained

        )

        expect_false(

            execution$fitted_models_retained

        )

        expect_true(execution$local_only)

        expect_false(result$metadata$export_eligible)

        expect_identical(dat, original)

    }
)


###### 44.12. Potential Identifier Generation Protection ####

test_that(
    "Omitted potential identifiers result in partial generation",
    {

        dat = data.frame(

            age = 20:79,

            income = seq(
                20000,
                80000,
                length.out = 60
            )

        )

        result = anonymise(

            data = dat,

            n = 100,

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        execution =
            result$generation$diagnostics$execution

        expect_true(

            result$types$details$age$potential_identifier

        )

        expect_identical(

            names(result$data),

            "income"

        )

        expect_identical(

            result$generation$status,

            "partially_generated"

        )

        expect_identical(

            execution$status,

            "partially_generated"

        )

        expect_identical(

            result$generation$diagnostics$omitted,

            "age"

        )

        expect_true(execution$output_valid)

        expect_false(execution$output_complete)

        expect_false(execution$output_discarded)

        expect_equal(

            execution$variable_coverage,

            0.5

        )

        expect_false(result$metadata$export_eligible)

    }
)


#### 45. Public Variable-Type Integration ####

###### 45.1. Public Automatic Type Generation ####

test_that(
    "Public generation integrates mixed statistical types",
    {

        dat = data.frame(

            age = rep(20:49, each = 2),

            income = seq(
                20000,
                80000,
                length.out = 60
            ),

            children = rep(
                0:3,
                length.out = 60
            ),

            employed = rep(
                c(TRUE, FALSE),
                length.out = 60
            ),

            gender = factor(

                rep(
                    c("Female", "Male"),
                    length.out = 60
                )

            ),

            education = ordered(

                rep(
                    c("Low", "Medium", "High"),
                    length.out = 60
                ),

                levels = c(
                    "Low",
                    "Medium",
                    "High"
                )

            )

        )

        result = anonymise(

            data = dat,

            n = 100,

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        diagnostics =
            result$generation$diagnostics$type_integration

        expect_identical(

            result$generation$status,

            "generated"

        )

        expect_identical(

            names(result$data),

            names(dat)

        )

        expect_equal(

            nrow(result$data),

            100

        )

        expect_true(is.numeric(result$data$age))

        expect_true(is.numeric(result$data$income))

        expect_true(is.numeric(result$data$children))

        expect_true(

            all(
                result$data$children >= 0,
                na.rm = TRUE
            )

        )

        expect_true(is.logical(result$data$employed))

        expect_true(is.factor(result$data$gender))

        expect_true(is.ordered(result$data$education))

        expect_identical(

            levels(result$data$education),

            levels(dat$education)

        )

        expect_true(

            all(diagnostics$variables$generated)

        )

        expect_equal(

            diagnostics$summary$generated,

            6

        )

        expect_true(

            diagnostics$identifier_protection_satisfied

        )

        expect_false(result$metadata$export_eligible)

    }
)


###### 45.2. Public Proportion Generation ####

test_that(
    "Public generation preserves proportion boundaries",
    {

        dat = data.frame(

            share = rep(

                seq(0.1, 0.9, length.out = 20),

                each = 3

            )

        )

        result = anonymise(

            data = dat,

            n = 100,

            types = list(
                share = "proportion"
            ),

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        diagnostics =
            result$generation$diagnostics$type_integration

        expect_identical(

            result$generation$status,

            "generated"

        )

        expect_true(

            all(

                result$data$share >= 0 &

                result$data$share <= 1,

                na.rm = TRUE

            )

        )

        expect_identical(

            diagnostics$variables$type,

            "proportion"

        )

        expect_identical(

            diagnostics$variables$source,

            "manual"

        )

        expect_true(

            diagnostics$variables$bounded_01

        )

    }
)


###### 45.3. Public Temporal Variable Generation ####

test_that(
    "Public generation preserves temporal variable classes",
    {

        dat = data.frame(

            interview_date = as.Date(

                rep(0:29, each = 2),

                origin = "2020-01-01"

            ),

            interview_time = as.POSIXct(

                rep(0:29, each = 2) * 3600,

                origin = "2020-01-01",

                tz = "UTC"

            ),

            travel_duration = as.difftime(

                rep(1:10, length.out = 60),

                units = "mins"

            )

        )

        result = anonymise(

            data = dat,

            n = 100,

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        expect_identical(

            result$generation$status,

            "generated"

        )

        expect_s3_class(

            result$data$interview_date,

            "Date"

        )

        expect_s3_class(

            result$data$interview_time,

            "POSIXct"

        )

        expect_s3_class(

            result$data$travel_duration,

            "difftime"

        )

        expect_equal(
            nrow(result$data),
            100
        )

    }
)


###### 45.4. Public Constant and Missing Variable Generation ####

test_that(
    "Public generation handles constant and entirely missing variables",
    {

        dat = data.frame(

            constant_value = rep(7.5, 60),

            missing_value = rep(NA_real_, 60)

        )

        result = anonymise(

            data = dat,

            n = 100,

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        expect_identical(

            result$generation$status,

            "generated"

        )

        expect_equal(

            result$data$constant_value,

            rep(7.5, 100)

        )

        expect_true(

            "missing_value" %in% names(result$data)

        )

        expect_length(

            result$data$missing_value,

            100

        )

        expect_true(

            all(is.na(result$data$missing_value))

        )

        expect_equal(

            nrow(result$data),

            100

        )

    }
)


###### 45.5. Public Identifier Omission ####

test_that(
    "Public generation explicitly reports protected identifiers",
    {

        dat = data.frame(

            id = 1:60,

            age = rep(20:49, each = 2)

        )

        result = anonymise(

            data = dat,

            n = 100,

            types = list(
                id = "identifier"
            ),

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        diagnostics =
            result$generation$diagnostics$type_integration

        expect_identical(

            result$generation$status,

            "partially_generated"

        )

        expect_identical(

            names(result$data),

            "age"

        )

        expect_identical(

            diagnostics$identifiers,

            "id"

        )

        expect_identical(

            diagnostics$ineligible,

            "id"

        )

        expect_true(

            diagnostics$identifier_protection_satisfied

        )

        expect_false(result$metadata$export_eligible)

    }
)


###### 45.6. Public Generation Without Eligible Variables ####

test_that(
    "Public generation reports unavailable identifier-only output",
    {

        dat = data.frame(id = 1:60)

        result = anonymise(

            data = dat,

            n = 100,

            types = list(
                id = "identifier"
            ),

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        expect_null(result$data)

        expect_false(

            result$generation$performed

        )

        expect_identical(

            result$generation$status,

            "not_generated"

        )

        expect_identical(

            result$generation$diagnostics$execution$status,

            "unavailable"

        )

        expect_false(result$metadata$export_eligible)

    }
)


#### 46. Public Distribution Selection Integration ####

###### 46.1. Explicit Numerical Distribution Generation ####

test_that(
    "Public generation supports explicit numerical distributions",
    {

        dat = data.frame(

            income = rep(

                seq(

                    20000.5,

                    80000.5,

                    length.out = 60

                ),

                2

            ),

            children = rep(

                0:5,

                20

            )

        )

        result = anonymise(

            data = dat,

            n = 200,

            types = list(

                children = "count"

            ),

            methods = list(

                income = "lognormal",

                children = "poisson"

            ),

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        diagnostics =

            result$generation$diagnostics$
                distribution_selection

        expect_identical(

            result$generation$status,

            "generated"

        )

        expect_equal(nrow(result$data), 200)

        expect_identical(

            names(result$data),

            names(dat)

        )

        expect_true(

            all(result$data$income > 0)

        )

        expect_true(

            all(result$data$children >= 0)

        )

        expect_identical(

            diagnostics$variables$actual_model,

            c("lognormal", "poisson")

        )

        expect_true(

            all(diagnostics$variables$fitted)

        )

        expect_equal(

            diagnostics$summary$explicit,

            2

        )

        expect_false(

            diagnostics$fitted_models_retained

        )

        expect_false(

            result$metadata$export_eligible

        )

    }
)


###### 46.2. Automatic Distribution Diagnostics ####

test_that(
    "Public automatic generation provides fitting diagnostics",
    {

        dat = data.frame(

            income = rep(

                seq(

                    20000.5,

                    80000.5,

                    length.out = 60

                ),

                2

            )

        )

        result = anonymise(

            data = dat,

            n = 100,

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        diagnostics =

            result$generation$diagnostics$
                distribution_selection

        expect_identical(

            result$generation$status,

            "generated"

        )

        expect_identical(

            diagnostics$variables$requested_model,

            "auto"

        )

        expect_true(

            diagnostics$variables$fitted

        )

        expect_false(

            is.na(

                diagnostics$variables$selected_model

            )

        )

        expect_equal(

            diagnostics$summary$automatic,

            1

        )

    }
)


###### 46.3. Explicit Distribution Failure Without Fallback ####

test_that(
    "Incompatible explicit methods are not silently replaced",
    {

        dat = data.frame(

            income = rep(

                seq(

                    20000.5,

                    80000.5,

                    length.out = 60

                ),

                2

            ),

            children = rep(

                0:5,

                20

            )

        )

        result = anonymise(

            data = dat,

            n = 100,

            types = list(

                children = "count"

            ),

            methods = list(

                children = "normal"

            ),

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        diagnostics =

            result$generation$diagnostics$
                distribution_selection$variables

        children = diagnostics[
            diagnostics$variable == "children",
            ,
            drop = FALSE
        ]

        expect_identical(

            result$generation$status,

            "partially_generated"

        )

        expect_identical(

            names(result$data),

            "income"

        )

        expect_identical(

            children$status,

            "incompatible"

        )

        expect_identical(

            children$fallback,

            "none"

        )

    }
)


###### 46.4. Explicit Distribution Fallback ####

test_that(
    "Authorised automatic fallback is reported explicitly",
    {

        dat = data.frame(

            children = rep(

                0:5,

                20

            )

        )

        result = anonymise(

            data = dat,

            n = 100,

            types = list(

                children = "count"

            ),

            methods = list(

                children = list(

                    method = "normal",

                    fallback = "auto"

                )

            ),

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        diagnostics =

            result$generation$diagnostics$
                distribution_selection

        expect_identical(

            result$generation$status,

            "generated"

        )

        expect_identical(

            diagnostics$variables$status,

            "fallback_generated"

        )

        expect_equal(

            diagnostics$summary$fallbacks,

            1

        )

        expect_equal(nrow(result$data), 100)

        expect_true(

            all(result$data$children >= 0)

        )

    }
)


#### 47. Public Bayesian Categorical Integration ####

###### 47.1. Explicit Dirichlet Generation ####

test_that(
    "Public generation supports explicit Dirichlet methods",
    {

        dat = data.frame(

            education = ordered(

                rep(

                    c("Low", "Medium", "High"),

                    each = 40

                ),

                levels = c(

                    "Low",

                    "Medium",

                    "High"

                )

            )

        )

        result = anonymise(

            data = dat,

            n = 200,

            methods = list(

                education = list(

                    method = "dirichlet",

                    alpha = 2,

                    probabilities = "posterior_mean"

                )

            ),

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        diagnostics =

            result$generation$diagnostics$
                categorical_generation

        expect_identical(

            result$generation$status,

            "generated"

        )

        expect_equal(

            nrow(result$data),

            200

        )

        expect_true(

            is.ordered(result$data$education)

        )

        expect_identical(

            levels(result$data$education),

            levels(dat$education)

        )

        expect_identical(

            diagnostics$variables$requested_model,

            "dirichlet"

        )

        expect_identical(

            diagnostics$variables$actual_model,

            "dirichlet_categorical"

        )

        expect_true(

            diagnostics$variables$user_prior

        )

        expect_true(

            diagnostics$variables$posterior_estimated

        )

        expect_identical(

            diagnostics$variables$probabilities,

            "posterior_mean"

        )

        expect_false(

            diagnostics$posterior_parameters_retained

        )

        expect_false(

            result$metadata$export_eligible

        )

    }
)


###### 47.2. Explicit Public Beta-Bernoulli Generation ####

test_that(
    "Public generation supports Beta-Bernoulli methods",
    {

        dat = data.frame(

            employed = rep(

                c(TRUE, FALSE),

                times = c(80, 40)

            )

        )

        result = anonymise(

            data = dat,

            n = 200,

            methods = list(

                employed = list(

                    method = "beta_bernoulli",

                    prior = 1

                )

            ),

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        diagnostics =

            result$generation$diagnostics$
                categorical_generation

        expect_identical(

            result$generation$status,

            "generated"

        )

        expect_type(

            result$data$employed,

            "logical"

        )

        expect_length(

            result$data$employed,

            200

        )

        expect_identical(

            diagnostics$variables$actual_model,

            "beta_bernoulli"

        )

        expect_true(

            diagnostics$variables$posterior_estimated

        )

        expect_true(

            diagnostics$variables$user_prior

        )

        expect_true(

            result$generation$categorical$
                observations_generated

        )

    }
)


###### 47.3. Mixed Numerical and Categorical Overrides ####

test_that(
    "Public generation combines numerical and Bayesian categorical methods",
    {

        dat = data.frame(

            income = rep(

                seq(

                    20000.5,

                    80000.5,

                    length.out = 60

                ),

                2

            ),

            country = factor(

                rep(

                    c("A", "B", "C"),

                    each = 40

                )

            ),

            employed = rep(

                c(TRUE, FALSE),

                60

            )

        )

        result = anonymise(

            data = dat,

            n = 200,

            methods = list(

                income = "lognormal",

                country = list(

                    method = "dirichlet",

                    prior = 1

                ),

                employed = "beta_bernoulli"

            ),

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        expect_identical(

            result$generation$status,

            "generated"

        )

        expect_identical(

            names(result$data),

            names(dat)

        )

        expect_equal(

            nrow(result$data),

            200

        )

        expect_true(

            all(result$data$income > 0)

        )

        expect_true(

            is.factor(result$data$country)

        )

        expect_true(

            is.logical(result$data$employed)

        )

        expect_identical(

            result$generation$diagnostics$
                distribution_selection$variables$
                    actual_model,

            c(

                "lognormal",

                "dirichlet_categorical",

                "beta_bernoulli"

            )

        )

        expect_equal(

            result$generation$diagnostics$
                categorical_generation$summary$explicit,

            2

        )

    }
)


###### 47.4. Automatic Categorical Generation Diagnostics ####

test_that(
    "Automatic categorical generation produces public diagnostics",
    {

        dat = data.frame(

            country = factor(

                rep(

                    c("A", "B", "C"),

                    each = 40

                )

            ),

            employed = rep(

                c(TRUE, FALSE),

                60

            )

        )

        result = anonymise(

            data = dat,

            n = 100,

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        diagnostics =

            result$generation$diagnostics$
                categorical_generation

        expect_identical(

            result$generation$status,

            "generated"

        )

        expect_equal(

            diagnostics$summary$automatic,

            2

        )

        expect_equal(

            diagnostics$summary$generated,

            2

        )

        expect_true(

            all(diagnostics$variables$generated)

        )

        expect_false(

            diagnostics$category_counts_retained

        )

        expect_false(

            diagnostics$fitted_models_retained

        )

    }
)


#### 48. Public Compositional Generation Integration ####

###### 48.1. Public Composition Diagnostics ####

test_that(
    "Public generation preserves composition totals and reports diagnostics",
    {

        x = rep(

            seq(0.1, 0.9, length.out = 60),

            2

        )

        dat = data.frame(

            share_a = x,

            share_b = 1 - x

        )

        result = anonymise(

            data = dat,

            n = 200,

            compositions = list(

                shares = c(

                    "share_a",

                    "share_b"

                )

            ),

            totals = 1,

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        diagnostics =

            result$generation$diagnostics$
                composition_generation

        expect_identical(

            result$generation$status,

            "generated"

        )

        expect_equal(nrow(result$data), 200)

        expect_equal(

            rowSums(result$data),

            rep(1, 200),

            tolerance = 1e-8

        )

        expect_true(

            all(as.matrix(result$data) >= 0)

        )

        expect_equal(

            diagnostics$counts$requested,

            1

        )

        expect_equal(

            diagnostics$counts$generated,

            1

        )

        expect_identical(

            diagnostics$groups$shares$model,

            "dirichlet"

        )

        expect_true(

            diagnostics$groups$shares$output$
                totals_preserved

        )

        expect_true(

            result$generation$compositional$
                composition_totals_preserved

        )

        expect_false(

            diagnostics$fitted_models_retained

        )

        expect_false(

            result$metadata$export_eligible

        )

    }
)


###### 48.2. Multiple Composition Groups ####

test_that(
    "Public generation supports distinct group-specific composition totals",
    {

        x = rep(

            seq(0.15, 0.75, length.out = 60),

            2

        )

        y = rep(

            seq(10.2, 80.2, length.out = 60),

            2

        )

        dat = data.frame(

            share_a = x,

            share_b = 1 - x,

            expense_a = y,

            expense_b = 100 - y

        )

        result = anonymise(

            data = dat,

            n = 200,

            compositions = list(

                shares = c(

                    "share_a",

                    "share_b"

                ),

                expenditure = c(

                    "expense_a",

                    "expense_b"

                )

            ),

            totals = c(

                shares = 1,

                expenditure = 100

            ),

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        expect_identical(

            result$generation$status,

            "generated"

        )

        expect_equal(

            rowSums(

                result$data[
                    ,
                    c("share_a", "share_b")
                ]

            ),

            rep(1, 200),

            tolerance = 1e-8

        )

        expect_equal(

            rowSums(

                result$data[
                    ,
                    c("expense_a", "expense_b")
                ]

            ),

            rep(100, 200),

            tolerance = 1e-8

        )

        expect_equal(

            result$generation$diagnostics$
                composition_generation$counts$generated,

            2

        )

        expect_identical(

            names(result$data),

            names(dat)

        )

    }
)


###### 48.3. Boundary Composition Omission ####

test_that(
    "Unsupported boundary compositions are omitted as complete groups",
    {

        x = c(

            0,

            rep(

                seq(0.2, 0.8, length.out = 30),

                2

            )

        )

        dat = data.frame(

            share_a = x,

            share_b = 1 - x,

            income = seq(

                20000.5,

                80000.5,

                length.out = 61

            )

        )

        result = anonymise(

            data = dat,

            n = 100,

            compositions = list(

                shares = c(

                    "share_a",

                    "share_b"

                )

            ),

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

        diagnostics =

            result$generation$diagnostics$
                composition_generation

        expect_identical(

            result$generation$status,

            "partially_generated"

        )

        expect_identical(

            names(result$data),

            "income"

        )

        expect_identical(

            diagnostics$groups$shares$status,

            "boundary_not_supported"

        )

        expect_false(

            diagnostics$groups$shares$
                zero_replacement_performed

        )

        expect_equal(

            diagnostics$counts$omitted,

            1

        )

    }
)


###### 48.4. Public Composition Specification Validation ####

test_that(
    "Invalid public composition specifications are rejected",
    {

        dat = data.frame(

            a = rep(0.3, 60),

            b = rep(0.7, 60),

            c = rep(0.3, 60)

        )

        expect_error(

            anonymise(

                data = dat,

                compositions = list(

                    first = c("a", "b"),

                    second = c("b", "c")

                ),

                method = "independent",

                generate = TRUE,

                warn = FALSE

            ),

            "ANON-G013"

        )

        expect_error(

            anonymise(

                data = dat,

                compositions = list(

                    shares = c("a", "b")

                ),

                totals = 100,

                method = "independent",

                generate = TRUE,

                warn = FALSE

            ),

            "ANON-G013"

        )

        expect_error(

            anonymise(

                data = dat,

                compositions = list(

                    shares = c("a", "b")

                ),

                methods = list(

                    a = "beta"

                ),

                method = "independent",

                generate = TRUE,

                warn = FALSE

            ),

            "ANON-G013"

        )

    }
)


#### 49. Public Multivariate Dependency Preservation ####


###### 49.1. Dependent Test Data ####

public_dependence_test_data = function() {

    set.seed(123)

    latent = rnorm(600)

    data.frame(

        income = 50000 + 5000 * latent,

        height = 170 + 5 * latent + rnorm(600),

        education = ordered(

            cut(

                latent,

                breaks = c(-Inf, -0.5, 0.5, Inf),

                labels = c("Low", "Medium", "High")

            )

        ),

        country = factor(

            ifelse(

                latent < -0.5,

                "A",

                ifelse(latent > 0.5, "C", "B")

            )

        )

    )
}


###### 49.2. Public Gaussian Copula Generation ####

test_that("Public copula generation preserves numerical dependence", {

    data = public_dependence_test_data()[
        ,
        c("income", "height"),
        drop = FALSE
    ]

    result = anonymise(

        data = data,

        n = 500,

        method = "copula",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$actual_method,

        "copula"

    )

    expect_equal(nrow(result$data), 500)

    expect_identical(

        names(result$data),

        names(data)

    )

    expect_true(

        cor(

            result$data$income,

            result$data$height,

            method = "spearman"

        ) > 0.65

    )

    expect_true(

        result$generation$diagnostics$
            dependence_generation$performed

    )

    expect_true(

        result$generation$multivariate$
            dependence_preservation_assessed

    )

})


###### 49.3. Independent Generation Comparison ####

test_that("Independent generation does not claim modelled dependence", {

    data = public_dependence_test_data()[
        ,
        c("income", "height"),
        drop = FALSE
    ]

    result = anonymise(

        data = data,

        n = 500,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$actual_method,

        "independent"

    )

    expect_false(

        result$generation$multivariate$
            dependence_modelled

    )

    expect_true(

        abs(

            cor(

                result$data$income,

                result$data$height,

                method = "spearman"

            )

        ) < 0.25

    )

    expect_true(

        result$generation$diagnostics$
            dependence_generation$performed

    )

})


###### 49.4. Mixed-Type Multivariate Generation ####

test_that("Conditional public generation supports mixed variable types", {

    data = public_dependence_test_data()

    result = anonymise(

        data = data,

        n = 500,

        method = "conditional",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_equal(nrow(result$data), 500)

    expect_identical(

        names(result$data),

        names(data)

    )

    expect_true(is.ordered(result$data$education))

    expect_true(is.factor(result$data$country))

    expect_true(

        result$generation$diagnostics$
            multivariate_generation$multivariate_requested

    )

    expect_true(

        result$generation$diagnostics$
            dependence_generation$performed

    )

})


###### 49.5. Automatic Multivariate Generation ####

test_that("Automatic generation retains the complete multivariate strategy", {

    result = anonymise(

        data = public_dependence_test_data(),

        n = 300,

        method = "auto",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$requested_method,

        "auto"

    )

    expect_identical(

        result$generation$actual_method,

        "conditional"

    )

    expect_true(

        result$generation$diagnostics$
            multivariate_generation$multivariate_requested

    )

    expect_true(

        result$generation$diagnostics$
            dependence_generation$performed

    )

})


###### 49.6. Single-Variable Dependence Assessment ####

test_that("Single-variable generation does not claim dependence preservation", {

    data = data.frame(

        income = rnorm(200, 50000, 5000)

    )

    result = anonymise(

        data = data,

        n = 100,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics = result$generation$diagnostics$
        dependence_generation

    expect_identical(

        diagnostics$status,

        "not_applicable"

    )

    expect_false(diagnostics$performed)

    expect_false(diagnostics$preservation_guaranteed)

    expect_equal(diagnostics$n_possible_pairs, 0)

    expect_equal(nrow(result$data), 100)

})


#### 50. Public Generation Reproducibility ####


###### 50.1. Reproducibility Across Generation Strategies ####

test_that("All public generation strategies support explicit reproducibility", {

    data = public_dependence_test_data()[
        ,
        c("income", "height"),
        drop = FALSE
    ]

    strategies = c(

        "independent",

        "copula",

        "conditional",

        "auto"

    )

    for (strategy in strategies) {

        set.seed(123)

        first = anonymise(

            data = data,

            n = 200,

            method = strategy,

            generate = TRUE,

            seed = 456,

            warn = FALSE

        )

        set.seed(789)

        second = anonymise(

            data = data,

            n = 200,

            method = strategy,

            generate = TRUE,

            seed = 456,

            warn = FALSE

        )

        expect_identical(

            first$generation$status,

            "generated"

        )

        expect_identical(

            second$generation$status,

            "generated"

        )

        expect_identical(

            first$data,

            second$data

        )

        expect_equal(nrow(first$data), 200)

    }

})


###### 50.2. Public Random State Preservation ####

test_that("Public generation preserves RNG state across generation strategies", {

    data = public_dependence_test_data()[
        ,
        c("income", "height"),
        drop = FALSE
    ]

    strategies = c(

        "independent",

        "copula",

        "conditional",

        "auto"

    )

    set.seed(123)

    original_seed = .Random.seed

    original_kind = RNGkind()

    for (strategy in strategies) {

        result = anonymise(

            data = data,

            n = 200,

            method = strategy,

            generate = TRUE,

            seed = 456,

            warn = FALSE

        )

        expect_identical(

            .Random.seed,

            original_seed

        )

        expect_identical(

            RNGkind(),

            original_kind

        )

        expect_true(

            result$generation$diagnostics$
                reproducibility$caller_random_seed_restored

        )

    }

})


###### 50.3. Distribution Override Reproducibility ####

test_that("Explicit distribution overrides remain reproducible", {

    data = public_dependence_test_data()

    methods = list(

        income = "normal",

        height = "normal",

        country = "dirichlet"

    )

    first = anonymise(

        data = data,

        n = 200,

        method = "independent",

        methods = methods,

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    second = anonymise(

        data = data,

        n = 200,

        method = "independent",

        methods = methods,

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    third = anonymise(

        data = data,

        n = 200,

        method = "independent",

        methods = methods,

        generate = TRUE,

        seed = 456,

        warn = FALSE

    )

    expect_identical(

        first$generation$status,

        "generated"

    )

    expect_identical(first$data, second$data)

    expect_false(

        identical(first$data, third$data)

    )

    expect_equal(nrow(first$data), 200)

})


###### 50.4. Compositional Generation Reproducibility ####

test_that("Public compositional generation is reproducible", {

    set.seed(123)

    shares = matrix(

        rgamma(900, shape = 5),

        ncol = 3

    )

    shares = shares / rowSums(shares)

    data = data.frame(

        housing = shares[, 1],

        food = shares[, 2],

        transport = shares[, 3]

    )

    compositions = list(

        expenditure = c(

            "housing",

            "food",

            "transport"

        )

    )

    first = anonymise(

        data = data,

        n = 200,

        method = "independent",

        compositions = compositions,

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    second = anonymise(

        data = data,

        n = 200,

        method = "independent",

        compositions = compositions,

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        first$generation$status,

        "generated"

    )

    expect_identical(first$data, second$data)

    expect_equal(

        rowSums(first$data),

        rep(1, 200),

        tolerance = 1e-8

    )

})


###### 50.5. Generation Without Explicit Seeds ####

test_that("Public generation without explicit seeds uses ambient randomness", {

    data = public_dependence_test_data()[
        ,
        c("income", "height"),
        drop = FALSE
    ]

    set.seed(123)

    original_seed = .Random.seed

    first = anonymise(

        data = data,

        n = 200,

        method = "independent",

        generate = TRUE,

        seed = NULL,

        warn = FALSE

    )

    expect_false(

        identical(

            .Random.seed,

            original_seed

        )

    )

    second = anonymise(

        data = data,

        n = 200,

        method = "independent",

        generate = TRUE,

        seed = NULL,

        warn = FALSE

    )

    expect_false(

        identical(first$data, second$data)

    )

    set.seed(123)

    repeated = anonymise(

        data = data,

        n = 200,

        method = "independent",

        generate = TRUE,

        seed = NULL,

        warn = FALSE

    )

    expect_identical(first$data, repeated$data)

    expect_identical(

        first$generation$diagnostics$
            reproducibility$mode,

        "ambient"

    )

})


###### 50.6. Public Reproducibility Diagnostics ####

test_that("Public generation returns consistent reproducibility diagnostics", {

    result = anonymise(

        data = public_dependence_test_data(),

        n = 200,

        method = "conditional",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics = result$generation$diagnostics$
        reproducibility

    expect_true(diagnostics$available)

    expect_true(diagnostics$seed_specified)

    expect_equal(diagnostics$requested_seed, 123)

    expect_identical(diagnostics$mode, "explicit")

    expect_true(diagnostics$deterministic_seed)

    expect_true(diagnostics$caller_random_seed_restored)

    expect_true(diagnostics$caller_rng_kind_restored)

    expect_true(diagnostics$local_only)

    expect_false(diagnostics$random_state_retained)

    expect_false(diagnostics$original_records_retained)

})


#### 51. Public Synthetic Dataset Assembly ####


###### 51.1. Complete Public Dataset Assembly ####

test_that("Public generation returns a correctly assembled dataset", {

    data = public_generation_test_data()

    result = anonymise(

        data = data,

        n = 200,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics = result$generation$diagnostics$
        dataset_assembly

    expect_identical(

        class(result$data),

        "data.frame"

    )

    expect_identical(

        names(result$data),

        names(data)

    )

    expect_equal(nrow(result$data), 200)

    expect_equal(ncol(result$data), ncol(data))

    expect_true(diagnostics$performed)

    expect_true(diagnostics$valid)

    expect_true(diagnostics$complete)

    expect_true(diagnostics$output_returned)

    expect_identical(

        diagnostics$status,

        "assembled"

    )

})


###### 51.2. Public Column Class Preservation ####

test_that("Public dataset assembly preserves supported column classes", {

    data = public_generation_test_data()

    result = anonymise(

        data = data,

        n = 200,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_type(result$data$income, "double")

    expect_type(result$data$height, "double")

    expect_type(result$data$children, "integer")

    expect_true(is.factor(result$data$gender))

    expect_type(result$data$employed, "logical")

    expect_identical(

        levels(result$data$gender),

        levels(data$gender)

    )

})


###### 51.3. Multivariate Dataset Assembly ####

test_that("Multivariate generation preserves the requested dataset schema", {

    data = public_dependence_test_data()

    result = anonymise(

        data = data,

        n = 200,

        method = "conditional",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics = result$generation$diagnostics$
        dataset_assembly

    expect_identical(

        names(result$data),

        names(data)

    )

    expect_true(is.ordered(result$data$education))

    expect_identical(

        levels(result$data$education),

        levels(data$education)

    )

    expect_true(diagnostics$valid)

    expect_true(diagnostics$complete)

    expect_true(diagnostics$column_order_preserved)

})


###### 51.4. Public Record Metadata Removal ####

test_that("Public generation does not retain original row names", {

    data = public_generation_test_data()

    rownames(data) = paste0(

        "original_record_",

        seq_len(nrow(data))

    )

    result = anonymise(

        data = data,

        n = 100,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        rownames(result$data),

        as.character(1:100)

    )

    expect_false(

        any(

            rownames(result$data) %in%

                rownames(data)

        )

    )

    expect_true(

        result$generation$diagnostics$
            dataset_assembly$row_names_reset

    )

    expect_false(

        result$generation$diagnostics$
            dataset_assembly$
                row_matching_information_retained

    )

})


###### 51.5. Partial Public Dataset Assembly ####

test_that("Protected variables remain omitted during dataset assembly", {

    set.seed(123)

    data = data.frame(

        id = seq_len(300),

        income = rnorm(300, 50000, 5000)

    )

    result = anonymise(

        data = data,

        types = list(

            id = "identifier"

        ),

        n = 200,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics = result$generation$diagnostics$
        dataset_assembly

    expect_identical(

        names(result$data),

        "income"

    )

    expect_equal(nrow(result$data), 200)

    expect_true(diagnostics$valid)

    expect_false(diagnostics$complete)

    expect_identical(

        diagnostics$omitted,

        "id"

    )

    expect_identical(

        diagnostics$status,

        "partially_assembled"

    )

    expect_identical(

        result$generation$status,

        "partially_generated"

    )

})


###### 51.6. Public Dataset Assembly Diagnostics ####

test_that("Public dataset assembly returns consistent structural diagnostics", {

    data = public_generation_test_data()

    result = anonymise(

        data = data,

        n = 150,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics = result$generation$diagnostics$
        dataset_assembly

    expect_equal(diagnostics$n_requested, 150)

    expect_equal(diagnostics$n_generated, 150)

    expect_equal(

        diagnostics$p_requested,

        ncol(data)

    )

    expect_equal(

        diagnostics$p_generated,

        ncol(result$data)

    )

    expect_identical(

        diagnostics$generated,

        names(result$data)

    )

    expect_length(diagnostics$omitted, 0)

    expect_length(diagnostics$invalid, 0)

    expect_s3_class(diagnostics$columns, "data.frame")

    expect_true(diagnostics$local_only)

    expect_false(diagnostics$original_records_retained)

    expect_false(diagnostics$fitted_models_retained)

    expect_false(diagnostics$output_discarded)

})


#### 52. Public Generation Metadata Integration ####


###### 52.1. Complete Public Generation Metadata ####

test_that("Public generation returns consistent completion metadata", {

    data = public_generation_test_data()

    result = anonymise(

        data = data,

        n = 200,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    completion = result$generation$diagnostics$completion

    expect_true(result$generation$complete)

    expect_true(result$metadata$generation_complete)

    expect_true(completion$complete)

    expect_true(completion$performed)

    expect_identical(

        completion$returned,

        names(result$data)

    )

    expect_equal(

        completion$n_returned,

        nrow(result$data)

    )

    expect_equal(

        completion$p_returned,

        ncol(result$data)

    )

    expect_equal(completion$variable_coverage, 1)

    expect_length(completion$omitted, 0)

})


###### 52.2. Requested and Executed Method Metadata ####

test_that("Automatic generation records requested and executed methods", {

    result = anonymise(

        data = public_dependence_test_data(),

        n = 200,

        method = "auto",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    completion = result$generation$diagnostics$completion

    expect_identical(

        completion$requested_method,

        "auto"

    )

    expect_identical(

        completion$attempted_method,

        "conditional"

    )

    expect_identical(

        completion$executed_method,

        "conditional"

    )

    expect_identical(

        result$metadata$requested_method,

        "auto"

    )

    expect_identical(

        result$metadata$executed_method,

        "conditional"

    )

    expect_identical(

        completion$returned_structure,

        "flat_data_frame"

    )

})


###### 52.3. Explicit Distribution Model Metadata ####

test_that("Public metadata records confirmed explicit generation models", {

    data = public_dependence_test_data()[
        ,
        c("income", "height"),
        drop = FALSE
    ]

    result = anonymise(

        data = data,

        n = 200,

        method = "independent",

        methods = list(

            income = "normal",

            height = "normal"

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    completion = result$generation$diagnostics$completion

    variables = completion$variables

    expect_identical(

        variables$actual_model,

        c("normal", "normal")

    )

    expect_true(

        all(variables$actual_model_known)

    )

    expect_equal(

        completion$actual_models_known,

        2

    )

    expect_equal(

        completion$actual_models_unknown,

        0

    )

    expect_true(

        result$generation$model_fitting$performed

    )

})


###### 52.4. Categorical Component Metadata ####

test_that("Public categorical metadata reflects returned observations", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 200,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    categorical = result$generation$categorical

    expect_true(categorical$performed)

    expect_true(categorical$observations_generated)

    expect_identical(

        categorical$status,

        "generated"

    )

    diagnostics = result$generation$diagnostics$
        categorical_generation$variables

    expect_true(

        all(diagnostics$returned[diagnostics$generated])

    )

})


###### 52.5. Compositional Component Metadata ####

test_that("Public composition metadata identifies returned groups", {

    set.seed(123)

    shares = matrix(

        rgamma(900, shape = 5),

        ncol = 3

    )

    shares = shares / rowSums(shares)

    data = data.frame(

        housing = shares[, 1],

        food = shares[, 2],

        transport = shares[, 3]

    )

    result = anonymise(

        data = data,

        n = 200,

        method = "independent",

        compositions = list(

            expenditure = c(

                "housing",

                "food",

                "transport"

            )

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    completion = result$generation$diagnostics$completion

    expect_identical(

        completion$requested_compositions,

        "expenditure"

    )

    expect_identical(

        completion$returned_compositions,

        "expenditure"

    )

    expect_true(

        result$generation$compositional$performed

    )

    expect_true(

        result$generation$compositional$
            composition_totals_preserved

    )

    expect_true(

        "compositional" %in%

            completion$dependence_components

    )

})


###### 52.6. Partial Public Generation Metadata ####

test_that("Partial public generation reports omitted protected variables", {

    set.seed(123)

    data = data.frame(

        id = seq_len(300),

        income = rnorm(300, 50000, 5000)

    )

    result = anonymise(

        data = data,

        types = list(

            id = "identifier"

        ),

        n = 200,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    completion = result$generation$diagnostics$completion

    expect_false(completion$complete)

    expect_true(completion$performed)

    expect_false(result$metadata$generation_complete)

    expect_false(result$metadata$fully_synthetic_generated)

    expect_identical(

        result$metadata$returned_variables,

        "income"

    )

    expect_identical(

        result$metadata$omitted_output_variables,

        "id"

    )

    expect_equal(

        result$metadata$variable_coverage,

        0.5

    )

})


###### 52.7. Metadata Privacy Boundaries ####

test_that("Generation completion does not imply privacy or export eligibility", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 100,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    completion = result$generation$diagnostics$completion

    expect_true(completion$complete)

    expect_true(result$metadata$generation_complete)

    expect_false(result$metadata$privacy_assessment_complete)

    expect_true(result$metadata$utility_assessment_complete)

    expect_false(result$metadata$export_eligible)

    expect_false(completion$original_records_retained)

    expect_false(completion$fitted_models_retained)

    expect_null(result$generation$models)

    expect_false(

        completion$dependence_preservation_guaranteed

    )

})


###### 52.8. Planning Metadata Compatibility ####

test_that("Planning mode does not claim completed generation", {

    result = anonymise(

        data = public_generation_test_data(),

        generate = FALSE,

        warn = FALSE

    )

    expect_null(result$data)

    expect_false(result$generation$performed)

    expect_identical(

        result$metadata$status,

        "planned"

    )

    expect_null(

        result$generation$diagnostics$completion

    )

    expect_false(result$metadata$export_eligible)

    expect_true(

        .anon_validate_planned_result(result)

    )

})


#### 53. Comprehensive Public Generation Integration ####

###### 53.1. Comprehensive Integration Test Data ####

public_integration_test_data = function() {

    data = public_dependence_test_data()

    n = nrow(data)

    set.seed(123)

    data$children = rep(

        0:5,

        length.out = n

    )

    data$employed = rep(

        c(TRUE, FALSE, TRUE),

        length.out = n

    )

    data$interview_date = as.Date(

        rep(0:29, length.out = n),

        origin = "2020-01-01"

    )

    data$constant_value = rep(

        7.5,

        n

    )

    data$missing_value = rep(

        NA_real_,

        n

    )

    expenditure = matrix(

        rgamma(n * 3, shape = 5),

        ncol = 3

    )

    expenditure = expenditure /
        rowSums(expenditure)

    data$housing = expenditure[, 1]

    data$food = expenditure[, 2]

    data$transport = expenditure[, 3]

    budget = matrix(

        rgamma(n * 2, shape = 5),

        ncol = 2

    )

    budget = 100 * budget /
        rowSums(budget)

    data$savings = budget[, 1]

    data$expenses = budget[, 2]

    rownames(data) = paste0(

        "original_record_",

        seq_len(n)

    )

    list(

        data = data,

        compositions = list(

            expenditure = c(

                "housing",

                "food",

                "transport"

            ),

            budget = c(

                "savings",

                "expenses"

            )

        ),

        totals = c(

            expenditure = 1,

            budget = 100

        )

    )
}


###### 53.2. Complete Mixed-Type Synthetic Generation ####

test_that("Complete public generation integrates all independent components", {

    fixture = public_integration_test_data()

    data = fixture$data

    original = data

    result = anonymise(

        data = data,

        n = 200,

        method = "independent",

        types = list(

            children = "count"

        ),

        methods = list(

            income = "normal",

            children = "poisson",

            country = "dirichlet"

        ),

        compositions = fixture$compositions,

        totals = fixture$totals,

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_s3_class(result, "anonymiser")

    expect_true(

        .anon_validate_generated_result(result)

    )

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_true(result$generation$complete)

    expect_true(result$metadata$fully_synthetic_generated)

    expect_identical(

        names(result$data),

        names(data)

    )

    expect_equal(nrow(result$data), 200)

    expect_equal(ncol(result$data), ncol(data))

    expect_type(result$data$income, "double")

    expect_type(result$data$children, "integer")

    expect_true(

        all(result$data$children >= 0)

    )

    expect_true(is.ordered(result$data$education))

    expect_true(is.factor(result$data$country))

    expect_type(result$data$employed, "logical")

    expect_s3_class(result$data$interview_date, "Date")

    expect_identical(

        levels(result$data$education),

        levels(data$education)

    )

    expect_identical(

        levels(result$data$country),

        levels(data$country)

    )

    expect_equal(

        result$data$constant_value,

        rep(7.5, 200)

    )

    expect_true(

        all(is.na(result$data$missing_value))

    )

    expect_equal(

        rowSums(

            result$data[
                ,
                fixture$compositions$expenditure,
                drop = FALSE
            ]

        ),

        rep(1, 200),

        tolerance = 1e-8

    )

    expect_equal(

        rowSums(

            result$data[
                ,
                fixture$compositions$budget,
                drop = FALSE
            ]

        ),

        rep(100, 200),

        tolerance = 1e-8

    )

    expect_true(

        result$generation$categorical$
            posterior_estimated

    )

    expect_true(

        result$generation$compositional$
            composition_totals_preserved

    )

    expect_identical(

        rownames(result$data),

        as.character(1:200)

    )

    expect_identical(data, original)

})


###### 53.3. Comprehensive Generation Reproducibility ####

test_that("Combined public generation components remain reproducible", {

    fixture = public_integration_test_data()

    data = fixture$data

    set.seed(456)

    original_seed = .Random.seed

    first = anonymise(

        data = data,

        n = 150,

        method = "independent",

        methods = list(

            income = "normal",

            country = "dirichlet"

        ),

        compositions = fixture$compositions,

        totals = fixture$totals,

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        .Random.seed,

        original_seed

    )

    set.seed(789)

    second_seed = .Random.seed

    second = anonymise(

        data = data,

        n = 150,

        method = "independent",

        methods = list(

            income = "normal",

            country = "dirichlet"

        ),

        compositions = fixture$compositions,

        totals = fixture$totals,

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        .Random.seed,

        second_seed

    )

    expect_identical(

        first$generation$status,

        "generated"

    )

    expect_identical(

        second$generation$status,

        "generated"

    )

    expect_identical(first$data, second$data)

    expect_identical(

        first$generation$diagnostics$
            completion$variables,

        second$generation$diagnostics$
            completion$variables

    )

    expect_true(

        first$generation$diagnostics$
            reproducibility$caller_random_seed_restored

    )

    expect_true(

        second$generation$diagnostics$
            reproducibility$caller_random_seed_restored

    )

})


###### 53.4. Automatic Multivariate and Compositional Integration ####

test_that("Automatic generation integrates statistical dependencies and compositions", {

    fixture = public_integration_test_data()

    data = fixture$data[
        ,
        c(

            "income",

            "height",

            "education",

            "country",

            fixture$compositions$expenditure

        ),
        drop = FALSE
    ]

    result = anonymise(

        data = data,

        n = 400,

        method = "auto",

        compositions = list(

            expenditure = fixture$
                compositions$expenditure

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    completion = result$generation$diagnostics$completion

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_identical(

        result$generation$actual_method,

        "conditional"

    )

    expect_equal(nrow(result$data), 400)

    expect_identical(

        names(result$data),

        names(data)

    )

    expect_true(

        cor(

            result$data$income,

            result$data$height,

            method = "spearman",

            use = "complete.obs"

        ) > 0.65

    )

    expect_true(

        cor(

            result$data$income,

            as.integer(result$data$education),

            method = "spearman",

            use = "complete.obs"

        ) > 0.4

    )

    expect_true(

        cor(

            result$data$income,

            as.integer(result$data$country),

            method = "spearman",

            use = "complete.obs"

        ) > 0.4

    )

    expect_equal(

        rowSums(

            result$data[
                ,
                fixture$compositions$expenditure,
                drop = FALSE
            ]

        ),

        rep(1, 400),

        tolerance = 1e-8

    )

    expect_identical(

        completion$returned_compositions,

        "expenditure"

    )

    expect_true(

        completion$dependence_preservation_assessed

    )

    expect_true(

        "compositional" %in%
            completion$dependence_components

    )

    expect_false(

        completion$dependence_preservation_guaranteed

    )

})


###### 53.5. Authorised and Unauthorised Fallback Integration ####

test_that("Public generation distinguishes strict methods from authorised fallback", {

    data = data.frame(

        income = rep(

            seq(

                20000.5,

                80000.5,

                length.out = 60

            ),

            2

        ),

        children = rep(

            0:5,

            20

        )

    )

    strict = anonymise(

        data = data,

        n = 180,

        method = "independent",

        types = list(

            children = "count"

        ),

        methods = list(

            children = "normal"

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    fallback = anonymise(

        data = data,

        n = 180,

        method = "independent",

        types = list(

            children = "count"

        ),

        methods = list(

            children = list(

                method = "normal",

                fallback = "auto"

            )

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        strict$generation$status,

        "partially_generated"

    )

    expect_identical(

        names(strict$data),

        "income"

    )

    expect_identical(

        fallback$generation$status,

        "generated"

    )

    expect_identical(

        names(fallback$data),

        names(data)

    )

    expect_equal(nrow(fallback$data), 180)

    strict_variables = strict$generation$diagnostics$
        completion$variables

    fallback_variables = fallback$generation$diagnostics$
        completion$variables

    strict_children = strict_variables[

        strict_variables$variable == "children",

        ,

        drop = FALSE

    ]

    fallback_children = fallback_variables[

        fallback_variables$variable == "children",

        ,

        drop = FALSE

    ]

    expect_false(strict_children$returned)

    expect_true(is.na(strict_children$actual_model))

    expect_true(fallback_children$returned)

    expect_identical(

        fallback_children$distribution_status,

        "fallback_generated"

    )

    expect_false(

        identical(

            fallback_children$actual_model,

            "normal"

        )

    )

    expect_type(fallback$data$children, "integer")

    expect_true(

        all(fallback$data$children >= 0)

    )

    expect_false(strict$metadata$generation_complete)

    expect_true(fallback$metadata$generation_complete)

})


###### 53.6. Combined Partial Generation Integration ####

test_that("Partial generation protects identifiers and maintains atomic composition groups", {

    x = c(

        0,

        rep(

            seq(0.2, 0.8, length.out = 30),

            2

        )

    )

    z = seq(

        0.1,

        0.9,

        length.out = length(x)

    )

    data = data.frame(

        id = seq_along(x),

        share_a = x,

        share_b = 1 - x,

        income = seq(

            20000.5,

            80000.5,

            length.out = length(x)

        ),

        share_c = z,

        share_d = 1 - z

    )

    result = anonymise(

        data = data,

        n = 150,

        method = "independent",

        types = list(

            id = "identifier"

        ),

        compositions = list(

            boundary = c(

                "share_a",

                "share_b"

            ),

            valid = c(

                "share_c",

                "share_d"

            )

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    completion = result$generation$diagnostics$completion

    expect_identical(

        result$generation$status,

        "partially_generated"

    )

    expect_equal(nrow(result$data), 150)

    expect_identical(

        names(result$data),

        c("income", "share_c", "share_d")

    )

    expect_identical(

        completion$omitted,

        c("id", "share_a", "share_b")

    )

    expect_equal(

        completion$variable_coverage,

        0.5

    )

    expect_identical(

        completion$returned_compositions,

        "valid"

    )

    expect_true(

        result$generation$compositional$performed

    )

    expect_false(

        result$generation$compositional$
            composition_totals_preserved

    )

    expect_identical(

        result$generation$compositional$status,

        "partially_generated"

    )

    expect_equal(

        rowSums(

            result$data[
                ,
                c("share_c", "share_d"),
                drop = FALSE
            ]

        ),

        rep(1, 150),

        tolerance = 1e-8

    )

    expect_true(

        result$generation$diagnostics$
            type_integration$identifier_protection_satisfied

    )

    expect_false(completion$complete)

    expect_false(result$metadata$fully_synthetic_generated)

    expect_false(result$metadata$export_eligible)

})


###### 53.7. Unavailable Generation Integration ####

test_that("Unavailable generation remains consistent across metadata layers", {

    data = data.frame(

        id = seq_len(100)

    )

    result = anonymise(

        data = data,

        n = 200,

        method = "independent",

        types = list(

            id = "identifier"

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    generation = result$generation

    execution = generation$diagnostics$execution

    assembly = generation$diagnostics$dataset_assembly

    completion = generation$diagnostics$completion

    expect_null(result$data)

    expect_identical(

        generation$status,

        "not_generated"

    )

    expect_identical(

        execution$status,

        "unavailable"

    )

    expect_identical(

        assembly$status,

        "unavailable"

    )

    expect_identical(

        completion$status,

        "not_generated"

    )

    expect_false(generation$performed)

    expect_false(generation$complete)

    expect_false(completion$output_returned)

    expect_equal(generation$n_generated, 0)

    expect_equal(generation$p_generated, 0)

    expect_equal(result$metadata$n_generated, 0)

    expect_equal(result$metadata$p_generated, 0)

    expect_equal(completion$variable_coverage, 0)

    expect_identical(

        completion$omitted,

        "id"

    )

    expect_null(completion$executed_method)

    expect_false(result$metadata$export_eligible)

})


###### 53.8. Statistical Engine Failure Integration ####

test_that("Public generation handles statistical engine failures safely", {

    testthat::local_mocked_bindings(

        .anon_generate_independent = function(...) {

            stop("Synthetic engine test failure")

        },

        .package = "AnonymiseR"

    )

    data = public_generation_test_data()

    original = data

    set.seed(123)

    original_seed = .Random.seed

    result = anonymise(

        data = data,

        n = 200,

        method = "independent",

        generate = TRUE,

        seed = 456,

        warn = FALSE

    )

    generation = result$generation

    execution = generation$diagnostics$execution

    completion = generation$diagnostics$completion

    expect_null(result$data)

    expect_identical(

        generation$status,

        "failed"

    )

    expect_identical(

        result$metadata$status,

        "failed"

    )

    expect_identical(

        execution$status,

        "failed"

    )

    expect_identical(

        completion$status,

        "failed"

    )

    expect_false(generation$performed)

    expect_false(generation$complete)

    expect_false(completion$output_returned)

    expect_false(result$metadata$generation_complete)

    expect_equal(completion$n_returned, 0)

    expect_equal(completion$p_returned, 0)

    expect_null(completion$executed_method)

    expect_null(generation$models)

    expect_false(result$metadata$export_eligible)

    expect_identical(data, original)

    expect_identical(

        .Random.seed,

        original_seed

    )

})


###### 53.9. Cross-Layer Generation Metadata Consistency ####

test_that("Generation metadata agrees across all public result components", {

    data = public_dependence_test_data()

    result = anonymise(

        data = data,

        n = 200,

        method = "conditional",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    generation = result$generation

    metadata = result$metadata

    execution = generation$diagnostics$execution

    assembly = generation$diagnostics$dataset_assembly

    completion = generation$diagnostics$completion

    expect_identical(

        generation$status,

        metadata$status

    )

    expect_identical(

        generation$status,

        execution$status

    )

    expect_identical(

        generation$status,

        completion$status

    )

    expect_identical(

        generation$complete,

        metadata$generation_complete

    )

    expect_identical(

        generation$complete,

        assembly$complete

    )

    expect_identical(

        generation$complete,

        completion$complete

    )

    observation_counts = c(

        nrow(result$data),

        generation$n_generated,

        metadata$n_generated,

        execution$n_returned,

        assembly$n_generated,

        completion$n_returned

    )

    expect_true(

        all(observation_counts == 200)

    )

    variable_counts = c(

        ncol(result$data),

        generation$p_generated,

        metadata$p_generated,

        execution$p_returned,

        assembly$p_generated,

        completion$p_returned

    )

    expect_true(

        all(variable_counts == ncol(data))

    )

    expect_identical(

        names(result$data),

        completion$returned

    )

    expect_identical(

        names(result$data),

        metadata$returned_variables

    )

    expect_identical(

        names(result$data),

        assembly$generated

    )

    expect_equal(

        execution$variable_coverage,

        completion$variable_coverage

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 53.10. Unsupported Generation Combinations ####

test_that("Unsupported execution combinations are rejected explicitly", {

    fixture = public_integration_test_data()

    data = fixture$data

    set.seed(123)

    original_seed = .Random.seed

    expect_error(

        anonymise(

            data = data,

            method = "copula",

            compositions = fixture$compositions,

            totals = fixture$totals,

            generate = TRUE,

            seed = 456,

            warn = FALSE

        ),

        "ANON-G013"

    )

    expect_error(

        anonymise(

            data = data,

            method = "conditional",

            methods = list(

                income = "normal"

            ),

            generate = TRUE,

            seed = 456,

            warn = FALSE

        ),

        "ANON-G013"

    )

    expect_error(

        anonymise(

            data = data,

            method = "independent",

            methods = list(

                housing = "beta"

            ),

            compositions = fixture$compositions,

            totals = fixture$totals,

            generate = TRUE,

            seed = 456,

            warn = FALSE

        ),

        "ANON-G013"

    )

    expect_identical(

        .Random.seed,

        original_seed

    )

})


###### 53.11. Selective Anonymisation Planning Compatibility ####

test_that("Selective anonymisation planning remains available", {

    data = public_generation_test_data()

    planned = anonymise(

        data = data,

        preserve = "gender",

        generate = FALSE,

        warn = FALSE

    )

    expect_s3_class(planned, "anonymiser")

    expect_null(planned$data)

    expect_identical(

        planned$metadata$status,

        "planned"

    )

    expect_false(planned$generation$performed)

    expect_false(planned$metadata$export_eligible)

    expect_true(

        .anon_validate_planned_result(planned)

    )

    expect_error(

        anonymise(

            data = data,

            preserve = "gender",

            method = "copula",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        ),

        "ANON-G013"

    )

})


###### 53.12. Final Generation Privacy Boundaries ####

test_that("Complete multivariate generation maintains public privacy boundaries", {

    result = anonymise(

        data = public_dependence_test_data(),

        n = 200,

        method = "conditional",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    generation = result$generation

    completion = generation$diagnostics$completion

    expect_true(generation$performed)

    expect_true(generation$complete)

    expect_true(result$metadata$fully_synthetic_generated)

    expect_true(completion$local_only)

    expect_false(completion$original_records_retained)

    expect_false(completion$fitted_models_retained)

    expect_false(

        generation$diagnostics$
            reproducibility$random_state_retained

    )

    expect_false(

        generation$diagnostics$
            dataset_assembly$
                row_matching_information_retained

    )

    expect_false(

        completion$dependence_preservation_guaranteed

    )

    expect_false(

        result$metadata$privacy_assessment_complete

    )

    expect_true(

        result$metadata$utility_assessment_complete

    )

    expect_false(result$metadata$export_eligible)

    expect_null(generation$models)

})


#### 54. Public Selective Variable Anonymisation ####

###### 54.1. Public Variable Exclusion ####

test_that("Public generation excludes explicitly selected variables", {

    data = public_generation_test_data()

    result = anonymise(

        data = data,

        exclude = c("gender", "employed"),

        n = 200,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics = result$generation$diagnostics$
        selection_integration

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_identical(

        names(result$data),

        setdiff(

            names(data),

            c("gender", "employed")

        )

    )

    expect_equal(nrow(result$data), 200)

    expect_true(diagnostics$complete)

    expect_true(diagnostics$excluded_protection_satisfied)

    expect_true(result$metadata$fully_synthetic_generated)

    expect_false(result$metadata$original_values_retained)

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 54.2. Explicit Synthetic Variable Selection ####

test_that("Public generation synthesises only explicitly selected output variables", {

    data = public_generation_test_data()

    selected = c("income", "height")

    result = anonymise(

        data = data,

        variables = selected,

        exclude = setdiff(

            names(data),

            selected

        ),

        n = 200,

        method = "copula",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        names(result$data),

        selected

    )

    expect_equal(ncol(result$data), 2)

    expect_equal(nrow(result$data), 200)

    expect_identical(

        result$metadata$synthetic_variables,

        selected

    )

    expect_true(result$metadata$fully_synthetic_generated)

    expect_false(result$metadata$original_values_retained)

})


###### 54.3. Explicit Variable Preservation ####

test_that("Public independent generation retains explicitly preserved variables", {

    data = public_generation_test_data()

    original = data

    result = anonymise(

        data = data,

        preserve = "gender",

        n = 200,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics = result$generation$diagnostics$
        selection_integration

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_equal(nrow(result$data), 200)

    expect_identical(

        names(result$data),

        names(data)

    )

    expect_identical(

        diagnostics$preserved,

        "gender"

    )

    expect_true(

        all(

            as.character(result$data$gender) %in%

                as.character(data$gender)

        )

    )

    expect_identical(

        levels(result$data$gender),

        levels(data$gender)

    )

    expect_true(result$metadata$generation_complete)

    expect_true(result$metadata$partially_synthetic_generated)

    expect_false(result$metadata$fully_synthetic_generated)

    expect_true(result$metadata$original_values_retained)

    expect_true(diagnostics$preservation_explicit)

    expect_false(

        diagnostics$cross_component_dependence_modelled

    )

    expect_false(result$metadata$export_eligible)

    expect_identical(data, original)

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 54.4. Combined Selection and Preservation ####

test_that("Public generation combines synthetic preserved and excluded variables", {

    data = public_generation_test_data()

    result = anonymise(

        data = data,

        variables = c("income", "height"),

        preserve = "gender",

        exclude = c("children", "employed"),

        methods = list(

            income = "normal"

        ),

        n = 150,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics = result$generation$diagnostics$
        selection_integration

    expect_identical(

        names(result$data),

        c("income", "height", "gender")

    )

    expect_equal(nrow(result$data), 150)

    expect_equal(diagnostics$p_synthetic, 2)

    expect_equal(diagnostics$p_preserved, 1)

    expect_equal(diagnostics$p_returned, 3)

    expect_equal(diagnostics$variable_coverage, 1)

    expect_true(diagnostics$complete)

    expect_true(diagnostics$excluded_protection_satisfied)

    expect_true(diagnostics$partially_synthetic_output)

    expect_identical(

        result$metadata$returned_preserved_variables,

        "gender"

    )

})


###### 54.5. Implicit Preservation Protection ####

test_that("Implicit preservation requires explicit execution authorisation", {

    data = public_generation_test_data()

    planned = anonymise(

        data = data,

        variables = "income",

        generate = FALSE,

        warn = FALSE

    )

    expect_true(

        length(planned$selection$implicit_preserve) > 0L

    )

    expect_error(

        anonymise(

            data = data,

            variables = "income",

            n = 100,

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        ),

        "ANON-G013"

    )

})


###### 54.6. Preserved Identifier Protection ####

test_that("Public selective generation prevents identifier preservation", {

    data = public_generation_test_data()

    data$id = seq_len(nrow(data))

    expect_error(

        anonymise(

            data = data,

            preserve = "id",

            n = 100,

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        ),

        "ANON-G013"

    )

})


###### 54.7. Preserved Sample Size Protection ####

test_that("Preserved variable integration does not silently resample observations", {

    data = public_generation_test_data()

    expect_error(

        anonymise(

            data = data,

            preserve = "gender",

            n = nrow(data) + 1L,

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        ),

        "ANON-G013"

    )

})


###### 54.8. Selective Generation Reproducibility ####

test_that("Selective generation preserves reproducibility and caller RNG state", {

    data = public_generation_test_data()

    set.seed(456)

    original_seed = .Random.seed

    first = anonymise(

        data = data,

        preserve = "gender",

        n = 150,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        .Random.seed,

        original_seed

    )

    second = anonymise(

        data = data,

        preserve = "gender",

        n = 150,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(first$data, second$data)

    expect_identical(

        .Random.seed,

        original_seed

    )

    expect_false(

        first$generation$diagnostics$
            selection_integration$
                row_matching_information_retained

    )

})


###### 54.9. Selective Generation Privacy Metadata ####

test_that("Partial synthesis explicitly identifies retained original values", {

    result = anonymise(

        data = public_generation_test_data(),

        preserve = "gender",

        n = 150,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics = result$generation$diagnostics$
        selection_integration

    expect_true(diagnostics$original_values_retained)

    expect_true(diagnostics$disclosure_assessment_required)

    expect_true(

        result$generation$diagnostics$
            original_records_retained

    )

    expect_true(

        result$metadata$
            preservation_disclosure_assessment_required

    )

    expect_false(

        result$metadata$privacy_assessment_complete

    )

    expect_false(result$metadata$export_eligible)

    expect_false(result$metadata$fully_synthetic_generated)

    expect_true(result$metadata$partially_synthetic_generated)

    expect_null(result$generation$models)

})


###### 54.10. Unavailable Selective Generation ####

test_that("Selective generation does not release original values without synthetic output", {

    data = data.frame(

        id = seq_len(100),

        country = factor(

            rep(c("A", "B"), 50)

        )

    )

    result = anonymise(

        data = data,

        preserve = "country",

        types = list(

            id = "identifier"

        ),

        n = 100,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_null(result$data)

    expect_identical(

        result$generation$status,

        "not_generated"

    )

    expect_false(result$generation$performed)

    expect_false(result$metadata$original_values_retained)

    expect_false(result$metadata$partially_synthetic_generated)

    expect_false(result$metadata$export_eligible)

    expect_length(

        result$metadata$returned_preserved_variables,

        0

    )

})


#### 55. Public Preserved Variable Alignment ####

###### 55.1. Preserved Alignment Test Data ####

public_preservation_alignment_test_data = function() {

    data = public_generation_test_data()

    data$gender = factor(

        as.character(data$gender),

        levels = c("A", "B", "C")

    )

    data$year = ifelse(

        data$gender == "A",

        2020L,

        2021L

    )

    missing = seq(

        1,

        nrow(data),

        by = 20

    )

    data$gender[missing] = NA

    data$year[missing] = NA_integer_

    data$year[

        seq(

            6,

            nrow(data),

            by = 20

        )

    ] = NA_integer_

    rownames(data) = paste0(

        "original_record_",

        seq_len(nrow(data))

    )

    data
}


###### 55.2. Complete Preserved Observation Alignment ####

test_that("Full sample preservation retains the original joint variable distribution", {

    data = public_preservation_alignment_test_data()

    result = anonymise(

        data = data,

        preserve = c("gender", "year"),

        n = nrow(data),

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    original_table = table(

        gender = data$gender,

        year = data$year,

        useNA = "always"

    )

    preserved_table = table(

        gender = result$data$gender,

        year = result$data$year,

        useNA = "always"

    )

    alignment = result$generation$diagnostics$
        preserved_alignment

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_equal(

        preserved_table,

        original_table

    )

    expect_true(alignment$alignment_verified)

    expect_true(alignment$values_verified)

    expect_true(alignment$missingness_verified)

    expect_true(alignment$full_source_sample)

    expect_false(alignment$replacement)

    expect_equal(

        alignment$n_unique_source_rows,

        nrow(data)

    )

    expect_equal(alignment$sampling_fraction, 1)

    expect_identical(

        levels(result$data$gender),

        levels(data$gender)

    )

})


###### 55.3. Partial Preserved Observation Alignment ####

test_that("Partial preservation retains valid original variable combinations", {

    data = public_preservation_alignment_test_data()

    result = anonymise(

        data = data,

        preserve = c("gender", "year"),

        n = 120,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    original_table = table(

        gender = data$gender,

        year = factor(

            data$year,

            levels = c(2020, 2021)

        ),

        useNA = "always"

    )

    preserved_table = table(

        gender = result$data$gender,

        year = factor(

            result$data$year,

            levels = c(2020, 2021)

        ),

        useNA = "always"

    )

    alignment = result$generation$diagnostics$
        preserved_alignment

    expect_equal(nrow(result$data), 120)

    expect_true(

        all(preserved_table <= original_table)

    )

    expect_true(alignment$alignment_verified)

    expect_equal(alignment$n_sampled, 120)

    expect_equal(alignment$n_unique_source_rows, 120)

    expect_equal(

        alignment$sampling_fraction,

        120 / nrow(data)

    )

    expect_false(alignment$full_source_sample)

    expect_false(alignment$replacement)

})


###### 55.4. Preservation Seed Independence ####

test_that("Changing synthetic models does not change preserved row selection", {

    data = public_preservation_alignment_test_data()

    set.seed(456)

    original_seed = .Random.seed

    automatic = anonymise(

        data = data,

        preserve = c("gender", "year"),

        n = 150,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    explicit = anonymise(

        data = data,

        preserve = c("gender", "year"),

        methods = list(

            income = "normal"

        ),

        n = 150,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        automatic$data[
            ,
            c("gender", "year")
        ],

        explicit$data[
            ,
            c("gender", "year")
        ]

    )

    expect_identical(

        .Random.seed,

        original_seed

    )

    expect_identical(

        automatic$generation$diagnostics$
            preserved_alignment$seed_mode,

        "derived"

    )

    expect_identical(

        explicit$generation$diagnostics$
            preserved_alignment$seed_mode,

        "derived"

    )

})


###### 55.5. Preserved Alignment Privacy Metadata ####

test_that("Preservation alignment records linkage risks without retaining row indices", {

    data = public_preservation_alignment_test_data()

    result = anonymise(

        data = data,

        preserve = c("gender", "year"),

        n = 120,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    alignment = result$generation$diagnostics$
        preserved_alignment

    expect_identical(

        alignment$status,

        "aligned"

    )

    expect_identical(

        alignment$sampling_method,

        "simple_random_without_replacement"

    )

    expect_true(alignment$original_values_retained)

    expect_true(alignment$linkage_possible)

    expect_true(alignment$disclosure_assessment_required)

    expect_false(alignment$source_row_indices_retained)

    expect_false(alignment$row_matching_information_retained)

    expect_null(alignment$indices)

    expect_null(alignment$source_indices)

    expect_identical(

        rownames(result$data),

        as.character(1:120)

    )

    expect_true(

        result$metadata$preserved_relationships_aligned

    )

    expect_true(

        result$metadata$preserved_values_verified

    )

    expect_true(

        result$metadata$preserved_missingness_verified

    )

    expect_true(

        result$metadata$preservation_linkage_possible

    )

    expect_false(result$metadata$export_eligible)

})


###### 55.6. Generation Without Preserved Variables ####

test_that("Fully synthetic generation does not claim preserved alignment", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 100,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    alignment = result$generation$diagnostics$
        preserved_alignment

    expect_identical(

        alignment$status,

        "not_requested"

    )

    expect_false(alignment$performed)

    expect_false(alignment$alignment_verified)

    expect_false(alignment$original_values_retained)

    expect_false(alignment$linkage_possible)

    expect_equal(alignment$n_sampled, 0)

    expect_false(

        result$metadata$preserved_relationships_aligned

    )

    expect_true(

        result$metadata$fully_synthetic_generated

    )

})


###### 55.7. Unavailable Preserved Alignment ####

test_that("Preservation alignment is unavailable when synthetic generation fails", {

    data = data.frame(

        id = seq_len(100),

        country = factor(

            rep(c("A", "B"), 50)

        )

    )

    result = anonymise(

        data = data,

        preserve = "country",

        types = list(

            id = "identifier"

        ),

        n = 100,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    alignment = result$generation$diagnostics$
        preserved_alignment

    expect_null(result$data)

    expect_identical(

        alignment$status,

        "unavailable"

    )

    expect_false(alignment$performed)

    expect_false(alignment$alignment_verified)

    expect_false(alignment$original_values_retained)

    expect_false(alignment$linkage_possible)

    expect_equal(alignment$n_sampled, 0)

    expect_false(

        result$metadata$
            preservation_disclosure_assessment_required

    )

})


#### 56. Public Conditional Generation with Preserved Variables ####

###### 56.1. Numerical Preserved Variable Conditioning ####

test_that("Public conditional generation models numerical preserved dependencies", {

    data = public_dependence_test_data()

    result = anonymise(

        data = data,

        preserve = "height",

        n = 400,

        method = "conditional",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics = result$generation$diagnostics$
        preserved_conditioning

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_equal(nrow(result$data), 400)

    expect_identical(

        names(result$data),

        names(data)

    )

    expect_true(diagnostics$performed)

    expect_true(

        "income" %in% diagnostics$conditioned

    )

    expect_true(

        cor(

            result$data$height,

            result$data$income,

            method = "spearman"

        ) > 0.65

    )

    expect_true(

        result$metadata$cross_component_dependence_modelled

    )

    expect_true(

        result$metadata$partially_synthetic_generated

    )

    expect_false(result$metadata$fully_synthetic_generated)

})


###### 56.2. Categorical Preserved Variable Conditioning ####

test_that("Public conditional generation models categorical predictor relationships", {

    data = public_dependence_test_data()

    result = anonymise(

        data = data,

        preserve = "country",

        exclude = "education",

        n = 400,

        method = "conditional",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics = result$generation$diagnostics$
        preserved_conditioning

    means = tapply(

        result$data$income,

        result$data$country,

        mean

    )

    expect_true(diagnostics$performed)

    expect_true(

        "country" %in% diagnostics$eligible_predictors

    )

    expect_true(

        "income" %in% diagnostics$conditioned

    )

    expect_true(

        means["C"] > means["B"]

    )

    expect_true(

        means["B"] > means["A"]

    )

    expect_true(

        means["C"] - means["A"] > 5000

    )

})


###### 56.3. Conditional Ordinal Generation ####

test_that("Public conditional generation preserves ordinal predictor dependencies", {

    data = public_dependence_test_data()

    result = anonymise(

        data = data,

        preserve = "height",

        n = 400,

        method = "conditional",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics = result$generation$diagnostics$
        preserved_conditioning

    expect_true(is.ordered(result$data$education))

    expect_identical(

        levels(result$data$education),

        levels(data$education)

    )

    expect_true(

        "education" %in% diagnostics$conditioned

    )

    expect_true(

        cor(

            result$data$height,

            as.integer(result$data$education),

            method = "spearman"

        ) > 0.4

    )

})


###### 56.4. Automatic Preserved Variable Conditioning ####

test_that("Automatic generation supports conditional preserved variable integration", {

    data = public_dependence_test_data()

    result = anonymise(

        data = data,

        preserve = "height",

        n = 200,

        method = "auto",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$requested_method,

        "auto"

    )

    expect_identical(

        result$generation$actual_method,

        "conditional"

    )

    expect_true(

        result$generation$diagnostics$
            preserved_conditioning$performed

    )

    expect_true(

        result$metadata$cross_component_dependence_modelled

    )

})


###### 56.5. Missing Preserved Predictor Values ####

test_that("Missing numerical predictors receive transparent unconditional fallback", {

    data = public_dependence_test_data()

    data$height[
        seq(1, nrow(data), by = 10)
    ] = NA_real_

    result = anonymise(

        data = data,

        preserve = "height",

        n = 400,

        method = "conditional",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    information = result$generation$diagnostics$
        preserved_conditioning$variables

    income = information[

        information$variable == "income",

        ,

        drop = FALSE

    ]

    expect_identical(

        income$status,

        "partially_conditioned"

    )

    expect_true(income$n_conditioned > 0L)

    expect_true(income$n_fallback > 0L)

    expect_equal(

        income$n_conditioned + income$n_fallback,

        400

    )

    expect_equal(

        income$n_fallback,

        sum(is.na(result$data$height))

    )

    expect_true(

        result$metadata$preserved_missingness_verified

    )

})


###### 56.6. Conditional Composition Protection ####

test_that("Preserved conditioning retains compositional group integrity", {

    fixture = public_integration_test_data()

    data = fixture$data[
        ,
        c(

            "income",

            "height",

            "housing",

            "food",

            "transport"

        ),
        drop = FALSE
    ]

    result = anonymise(

        data = data,

        preserve = "height",

        compositions = list(

            expenditure = c(

                "housing",

                "food",

                "transport"

            )

        ),

        n = 200,

        method = "conditional",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics = result$generation$diagnostics$
        preserved_conditioning

    expect_true(

        "income" %in% diagnostics$conditioned

    )

    expect_equal(

        rowSums(

            result$data[
                ,
                c("housing", "food", "transport")
            ]

        ),

        rep(1, 200),

        tolerance = 1e-8

    )

    components = diagnostics$variables[

        diagnostics$variables$variable %in%
            c("housing", "food", "transport"),

        ,

        drop = FALSE

    ]

    expect_true(

        all(

            components$reason ==

                "compositional_conditioning_unavailable"

        )

    )

    expect_true(

        result$generation$compositional$
            composition_totals_preserved

    )

})


###### 56.7. Conditional Preservation Reproducibility ####

test_that("Conditional preserved generation is reproducible and seed isolated", {

    data = public_dependence_test_data()

    set.seed(456)

    original_seed = .Random.seed

    first = anonymise(

        data = data,

        preserve = "height",

        n = 200,

        method = "conditional",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    second = anonymise(

        data = data,

        preserve = "height",

        n = 200,

        method = "conditional",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    independent = anonymise(

        data = data,

        preserve = "height",

        n = 200,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(first$data, second$data)

    expect_identical(

        first$data$height,

        independent$data$height

    )

    expect_identical(

        .Random.seed,

        original_seed

    )

    expect_true(

        first$metadata$preserved_relationships_aligned

    )

    expect_false(

        independent$metadata$cross_component_dependence_modelled

    )

})


###### 56.8. Unavailable Conditional Predictor Integration ####

test_that("Unavailable preserved predictors do not imply modelled dependence", {

    data = data.frame(

        income = rnorm(300, 50000, 5000),

        group = factor(rep("A", 300))

    )

    result = anonymise(

        data = data,

        preserve = "group",

        n = 150,

        method = "conditional",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics = result$generation$diagnostics$
        preserved_conditioning

    expect_false(diagnostics$performed)

    expect_length(diagnostics$conditioned, 0)

    expect_false(

        result$metadata$cross_component_dependence_modelled

    )

    expect_true(

        result$metadata$partially_synthetic_generated

    )

})


###### 56.9. Conditional Generation Privacy Boundaries ####

test_that("Conditional generation preserves original-value disclosure boundaries", {

    result = anonymise(

        data = public_dependence_test_data(),

        preserve = "height",

        n = 200,

        method = "conditional",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics = result$generation$diagnostics$
        preserved_conditioning

    expect_true(diagnostics$performed)

    expect_false(

        diagnostics$original_target_values_resampled

    )

    expect_false(diagnostics$fitted_models_retained)

    expect_false(

        diagnostics$dependence_preservation_guaranteed

    )

    expect_true(

        result$metadata$preservation_linkage_possible

    )

    expect_false(result$metadata$export_eligible)

    expect_null(result$generation$models)

    expect_true(
        .anon_validate_generated_result(result)
    )

})


#### 57. Public Variable Transformation Integration ####

###### 57.1. Generalised Variable Integration ####

test_that("Public generation integrates generalised variables", {

    data = public_generation_test_data()

    result = anonymise(

        data = data,

        variables = setdiff(
            names(data),
            "income"
        ),

        transform = list(

            income = list(

                method = "generalise",

                width = 1000

            )

        ),

        n = 150,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_identical(

        names(result$data),

        names(data)

    )

    expect_equal(

        nrow(result$data),

        150

    )

    expect_true(

        all(result$data$income %% 1000 == 0)

    )

    expect_identical(

        class(result$data$income),

        class(data$income)

    )

    expect_equal(

        result$metadata$p_transformed,

        1

    )

    expect_identical(

        result$metadata$returned_transformed_variables,

        "income"

    )

    expect_false(

        "income" %in% result$metadata$synthetic_variables

    )

    expect_false(

        result$metadata$fully_synthetic_generated

    )

    expect_true(

        result$metadata$partially_synthetic_generated

    )

    expect_true(

        result$metadata$original_derived_values_retained

    )

    expect_true(

        result$metadata$transformation_disclosure_assessment_required

    )

    expect_false(

        result$metadata$transformation_privacy_verified

    )

    expect_false(

        result$metadata$export_eligible

    )

})


###### 57.2. Multiple Transformation Integration ####

test_that("Public generation supports multiple transformations", {

    data = public_generation_test_data()

    result = anonymise(

        data = data,

        variables = c(
            "children",
            "employed"
        ),

        transform = list(

            income = list(

                method = "round",

                digits = -3

            ),

            height = list(

                method = "clip",

                lower = 160,

                upper = 180

            ),

            gender = "redact"

        ),

        n = 100,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        names(result$data),

        names(data)

    )

    expect_equal(

        result$metadata$p_transformed,

        3

    )

    expect_equal(

        result$metadata$p_synthetic,

        2

    )

    expect_true(

        all(result$data$income %% 1000 == 0)

    )

    expect_true(

        all(result$data$height >= 160)

    )

    expect_true(

        all(result$data$height <= 180)

    )

    expect_s3_class(

        result$data$gender,

        "factor"

    )

    expect_identical(

        levels(result$data$gender),

        "[REDACTED]"

    )

    expect_true(

        all(result$data$gender == "[REDACTED]")

    )

    expect_true(

        result$generation$diagnostics$transformation$complete

    )

})


###### 57.3. Preserved and Transformed Alignment ####

test_that("Preserved and transformed variables share original row alignment", {

    data = public_generation_test_data()

    data$year = ifelse(

        data$gender == "A",

        2021L,

        2026L

    )

    result = anonymise(

        data = data,

        variables = c(
            "income",
            "height",
            "children",
            "employed"
        ),

        preserve = "gender",

        transform = list(

            year = list(

                method = "generalise",

                width = 5

            )

        ),

        n = 150,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expected = ifelse(

        result$data$gender == "A",

        2020L,

        2025L

    )

    expect_identical(

        result$data$year,

        expected

    )

    expect_true(

        result$metadata$preserved_relationships_aligned

    )

    expect_true(

        result$metadata$transformed_relationships_aligned

    )

    expect_equal(

        result$metadata$p_preserved,

        1

    )

    expect_equal(

        result$metadata$p_transformed,

        1

    )

    expect_false(

        result$generation$diagnostics$
            transformation$source_indices_retained

    )

    expect_false(

        result$generation$diagnostics$
            selection_integration$row_matching_information_retained

    )

})


###### 57.4. Reproducible Variable Transformations ####

test_that("Public transformations are reproducible", {

    data = public_generation_test_data()

    execute = function() {

        anonymise(

            data = data,

            variables = c(
                "height",
                "children",
                "employed"
            ),

            preserve = "gender",

            transform = list(

                income = list(

                    method = "generalise",

                    width = 1000

                )

            ),

            n = 100,

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

    }

    first = execute()

    second = execute()

    expect_identical(

        first$data,

        second$data

    )

    expect_identical(

        first$generation$diagnostics$transformation,

        second$generation$diagnostics$transformation

    )

    expect_true(

        first$metadata$transformation_classes_preserved

    )

    expect_true(

        first$metadata$transformation_missingness_preserved

    )

})


###### 57.5. Invalid Public Transformation Requests ####

test_that("Invalid public transformations are rejected", {

    data = public_generation_test_data()

    expect_error(

        anonymise(

            data = data,

            variables = setdiff(
                names(data),
                "income"
            ),

            transform = list(

                income = list(

                    method = "generalise",

                    width = -5

                )

            ),

            generate = TRUE,

            warn = FALSE

        ),

        "ANON-G013"

    )

    expect_error(

        anonymise(

            data = data,

            variables = setdiff(
                names(data),
                "gender"
            ),

            transform = list(

                gender = list(

                    method = "round",

                    digits = 2

                )

            ),

            generate = TRUE,

            warn = FALSE

        ),

        "ANON-G013"

    )

    expect_error(

        anonymise(

            data = data,

            variables = setdiff(
                names(data),
                "income"
            ),

            transform = list(

                income = list(

                    method = "generalise",

                    width = 1000

                )

            ),

            n = nrow(data) + 1L,

            generate = TRUE,

            warn = FALSE

        ),

        "ANON-G013"

    )

})


###### 57.6. Identifier Transformation Protection ####

test_that("General transformations cannot bypass identifier protection", {

    data = public_generation_test_data()

    data$id = seq_len(nrow(data))

    expect_error(

        anonymise(

            data = data,

            variables = setdiff(
                names(data),
                "id"
            ),

            transform = list(

                id = list(

                    method = "generalise",

                    width = 10

                )

            ),

            types = list(

                id = "identifier"

            ),

            n = 100,

            generate = TRUE,

            warn = FALSE

        ),

        "ANON-G013"

    )

})


###### 57.7. Unavailable Synthetic Component Protection ####

test_that("Unavailable generation does not release transformed original data", {

    data = data.frame(

        id = 1:100,

        income = rep(

            c(20000.5, 30000.5),

            50

        )

    )

    result = anonymise(

        data = data,

        variables = "id",

        transform = list(

            income = list(

                method = "generalise",

                width = 1000

            )

        ),

        types = list(

            id = "identifier"

        ),

        n = 100,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_null(result$data)

    expect_false(

        result$generation$diagnostics$transformation$performed

    )

    expect_false(

        result$metadata$generation_complete

    )

    expect_false(

        result$metadata$original_derived_values_retained

    )

    expect_false(

        result$metadata$export_eligible

    )

})


#### 58. Public Identifier and Text Protection Integration ####

###### 58.1. Synthetic Identifier Integration ####

test_that("Public generation integrates synthetic identifiers", {

    data = public_generation_test_data()

    data$id = seq_len(nrow(data))

    result = anonymise(

        data = data,

        variables = setdiff(
            names(data),
            "id"
        ),

        transform = list(

            id = "synthetic_id"

        ),

        types = list(

            id = "identifier"

        ),

        n = 150,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_identical(

        names(result$data),

        names(data)

    )

    expect_type(

        result$data$id,

        "character"

    )

    expect_equal(

        anyDuplicated(result$data$id),

        0

    )

    expect_false(

        any(result$data$id %in% as.character(data$id))

    )

    expect_equal(

        result$metadata$p_replaced,

        1

    )

    expect_identical(

        result$metadata$synthetic_identifier_variables,

        "id"

    )

    expect_false(

        result$metadata$original_derived_values_retained

    )

    expect_false(

        result$metadata$original_information_retained

    )

    expect_true(

        result$metadata$replacement_collision_checked

    )

    expect_false(

        result$metadata$original_replacement_values_reproduced

    )

    expect_false(

        result$metadata$replacement_privacy_verified

    )

    expect_false(

        result$metadata$export_eligible

    )

})


###### 58.2. Sensitive Text Replacement ####

test_that("Public generation replaces sensitive original text", {

    data = public_generation_test_data()

    data$notes = paste(

        "Private observation",

        seq_len(nrow(data))

    )

    result = anonymise(

        data = data,

        variables = setdiff(
            names(data),
            "notes"
        ),

        transform = list(

            notes = "text_placeholder"

        ),

        types = list(

            notes = "text"

        ),

        n = 100,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$data$notes,

        rep("[TEXT REDACTED]", 100)

    )

    expect_false(

        any(result$data$notes %in% data$notes)

    )

    expect_identical(

        result$metadata$text_placeholder_variables,

        "notes"

    )

    expect_true(

        result$metadata$synthetic_with_replacements

    )

    expect_false(

        result$metadata$original_derived_values_retained

    )

    expect_false(

        result$metadata$fully_synthetic_generated

    )

    expect_true(

        result$metadata$replacement_disclosure_assessment_required

    )

})


###### 58.3. Expanded Replacement Sample Sizes ####

test_that("Replacement variables permit expanded synthetic sample sizes", {

    data = public_generation_test_data()

    data$id = paste0(

        "SYN-",

        seq_len(nrow(data))

    )

    data$notes = rep(

        "Private information",

        nrow(data)

    )

    result = anonymise(

        data = data,

        variables = setdiff(
            names(data),
            c("id", "notes")
        ),

        transform = list(

            id = "synthetic_id",

            notes = "text_placeholder"

        ),

        n = 500,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_equal(

        nrow(result$data),

        500

    )

    expect_equal(

        anyDuplicated(result$data$id),

        0

    )

    expect_false(

        any(result$data$id %in% data$id)

    )

    expect_false(

        any(result$data$notes %in% data$notes)

    )

    expect_equal(

        result$metadata$p_replaced,

        2

    )

    expect_equal(

        result$metadata$p_original_derived,

        0

    )

    expect_equal(

        result$generation$diagnostics$
            transformation$n_source_rows,

        0

    )

    expect_false(

        result$generation$diagnostics$
            identifier_text_protection$uses_original_rows

    )

})


###### 58.4. Mixed Transformation and Replacement Integration ####

test_that("Replacement and original-derived transformations remain distinct", {

    data = public_generation_test_data()

    data$id = seq_len(nrow(data))

    data$year = ifelse(

        data$gender == "A",

        2021L,

        2026L

    )

    result = anonymise(

        data = data,

        variables = c(
            "income",
            "height",
            "children",
            "employed"
        ),

        preserve = "gender",

        transform = list(

            id = "synthetic_id",

            year = list(

                method = "generalise",

                width = 5

            )

        ),

        n = 150,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_equal(

        result$metadata$p_transformed,

        2

    )

    expect_equal(

        result$metadata$p_replaced,

        1

    )

    expect_equal(

        result$metadata$p_original_derived,

        1

    )

    expect_identical(

        result$metadata$returned_replaced_variables,

        "id"

    )

    expect_identical(

        result$metadata$original_derived_transformed_variables,

        "year"

    )

    expect_true(

        result$metadata$original_information_retained

    )

    expect_identical(

        result$data$year,

        ifelse(

            result$data$gender == "A",

            2020L,

            2025L

        )

    )

    expect_true(

        result$metadata$transformed_relationships_aligned

    )

    expect_equal(

        anyDuplicated(result$data$id),

        0

    )

})


###### 58.5. Unavailable Generation Replacement Protection ####

test_that("Unavailable generation does not claim completed replacements", {

    data = data.frame(

        id = seq_len(100),

        notes = rep(

            "Private information",

            100

        )

    )

    result = anonymise(

        data = data,

        variables = "id",

        transform = list(

            notes = "text_placeholder"

        ),

        types = list(

            id = "identifier",

            notes = "text"

        ),

        n = 100,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_null(

        result$data

    )

    expect_false(

        result$generation$diagnostics$
            identifier_text_protection$performed

    )

    expect_false(

        result$generation$diagnostics$
            identifier_text_protection$complete

    )

    expect_equal(

        result$metadata$p_replaced,

        0

    )

    expect_false(

        result$metadata$replacement_collision_checked

    )

    expect_false(

        result$metadata$export_eligible

    )

})


#### 59. Public Missingness Generation Integration ####

###### 59.1. Independent Missingness Generation ####

test_that("Public generation integrates independent missingness", {

    data = public_generation_test_data()

    data$income[1:90] = NA_real_

    result = anonymise(

        data = data,

        n = 1000,

        method = "independent",

        missing_method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_true(

        result$metadata$missingness_generation_performed

    )

    expect_true(

        result$metadata$missingness_generated

    )

    expect_lt(

        abs(

            mean(is.na(result$data$income)) -

            mean(is.na(data$income))

        ),

        0.08

    )

    expect_equal(

        nrow(result$data),

        1000

    )

    expect_identical(

        names(result$data),

        names(data)

    )

})


###### 59.2. Joint Missingness Generation ####

test_that("Public generation preserves joint missingness patterns", {

    data = public_generation_test_data()

    data$income[1:90] = NA_real_

    data$height[1:90] = NA_real_

    result = anonymise(

        data = data,

        n = 1000,

        method = "independent",

        missing_method = "joint",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_true(

        result$metadata$missingness_generation_performed

    )

    expect_identical(

        is.na(result$data$income),

        is.na(result$data$height)

    )

    expect_lt(

        abs(

            mean(is.na(result$data$income)) - 0.3

        ),

        0.08

    )

})


###### 59.3. Conditional Missingness Generation ####

test_that("Public generation integrates conditional missingness predictors", {

    data = public_generation_test_data()

    group_a = which(data$gender == "A")

    group_b = which(data$gender == "B")

    data$income[c(

        group_a[1:15],

        group_b[1:105]

    )] = NA_real_

    result = anonymise(

        data = data,

        n = 1500,

        method = "independent",

        missing_method = "conditional",

        missing_predictors = list(

            income = "gender"

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_true(

        result$metadata$missingness_generation_performed

    )

    rate_a = mean(

        is.na(

            result$data$income[
                result$data$gender == "A"
            ]

        )

    )

    rate_b = mean(

        is.na(

            result$data$income[
                result$data$gender == "B"
            ]

        )

    )

    expect_gt(

        rate_b - rate_a,

        0.3

    )

})


###### 59.4. Disabled Missingness Generation ####

test_that("Public missingness generation can be disabled", {

    data = public_generation_test_data()

    data$income[1:90] = NA_real_

    result = anonymise(

        data = data,

        n = 100,

        method = "independent",

        missing_method = "none",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$metadata$missingness_generation_status,

        "disabled"

    )

    expect_false(

        result$metadata$missingness_generation_performed

    )

    expect_false(

        result$metadata$missingness_generated

    )

})


###### 59.5. Missingness Reproducibility ####

test_that("Public missingness generation is reproducible", {

    data = public_generation_test_data()

    data$income[1:90] = NA_real_

    execute = function() {

        anonymise(

            data = data,

            n = 150,

            method = "independent",

            missing_method = "joint",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

    }

    first = execute()

    second = execute()

    expect_identical(

        first$data,

        second$data

    )

    expect_identical(

        first$generation$diagnostics$missing_generation,

        second$generation$diagnostics$missing_generation

    )

})


###### 59.6. Preserved Variable Missingness Protection ####

test_that("Missingness generation does not modify preserved variables", {

    data = public_generation_test_data()

    data$income[1:90] = NA_real_

    data$year = ifelse(

        data$gender == "A",

        2021L,

        2026L

    )

    result = anonymise(

        data = data,

        variables = c(
            "income",
            "height",
            "children",
            "employed"
        ),

        preserve = c(
            "gender",
            "year"
        ),

        n = 150,

        method = "independent",

        missing_method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$data$year,

        ifelse(

            result$data$gender == "A",

            2021L,

            2026L

        )

    )

    expect_false(

        any(

            c("gender", "year") %in%

                result$generation$diagnostics$
                    missing_generation$evaluated

        )

    )

    expect_true(

        result$metadata$preserved_values_verified

    )

})


###### 59.7. Replacement Variable Missingness Protection ####

test_that("Missingness generation does not modify replacement identifiers", {

    data = public_generation_test_data()

    data$income[1:90] = NA_real_

    data$id = seq_len(nrow(data))

    result = anonymise(

        data = data,

        variables = setdiff(
            names(data),
            "id"
        ),

        transform = list(

            id = "synthetic_id"

        ),

        n = 150,

        method = "independent",

        missing_method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_false(

        anyNA(result$data$id)

    )

    expect_equal(

        anyDuplicated(result$data$id),

        0

    )

    expect_false(

        "id" %in%

            result$generation$diagnostics$
                missing_generation$evaluated

    )

})


###### 59.8. Missingness Predictor Protection ####

test_that("Missingness predictors cannot reference excluded variables", {

    data = public_generation_test_data()

    expect_error(

        anonymise(

            data = data,

            exclude = "gender",

            missing_method = "conditional",

            missing_predictors = list(

                income = "gender"

            ),

            generate = TRUE,

            warn = FALSE

        ),

        "ANON-G013"

    )

})


#### 60. Public Structural Constraint Integration ####

###### 60.1. Variable-Specific Constraints ####

test_that("Public generation satisfies numerical constraints", {

    data = public_generation_test_data()

    result = anonymise(

        data = data,

        n = 150,

        method = "independent",

        constraints = list(

            income = list(

                min = 25000,

                max = 45000

            )

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_equal(

        nrow(result$data),

        150

    )

    expect_true(

        all(result$data$income >= 25000)

    )

    expect_true(

        all(result$data$income <= 45000)

    )

    expect_true(

        result$metadata$constraints_satisfied

    )

    expect_true(

        result$metadata$constraint_assessment_complete

    )

    expect_equal(

        result$metadata$constraint_violated_checks,

        0

    )

})


###### 60.2. Accounting Identity Integration ####

test_that("Public constraint repair restores accounting identities", {

    data = public_generation_test_data()

    data$capital_income =

        data$income * 0.1

    data$total_income =

        data$income + data$capital_income

    result = anonymise(

        data = data,

        n = 150,

        method = "independent",

        constraint_rules = list(

            accounting_identity = list(

                type = "sum",

                components = c(
                    "income",
                    "capital_income"
                ),

                target = "total_income",

                repair = TRUE

            )

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_equal(

        result$data$total_income,

        result$data$income + result$data$capital_income

    )

    expect_true(

        result$metadata$constraints_satisfied

    )

    expect_true(

        result$generation$constraints$
            deterministic_repair_performed

    )

})


###### 60.3. Preserved Variable Constraint Protection ####

test_that("Public constraint repair protects preserved variables", {

    data = public_generation_test_data()

    data$hours = ifelse(

        data$employed,

        data$height / 5,

        0

    )

    result = anonymise(

        data = data,

        variables = setdiff(

            names(data),

            "employed"

        ),

        preserve = "employed",

        n = 150,

        method = "independent",

        constraint_rules = list(

            structural_zero = list(

                type = "conditional",

                when = "employed",

                equals = FALSE,

                target = "hours",

                value = 0,

                repair = TRUE

            )

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_true(

        all(

            result$data$hours[
                !result$data$employed
            ] == 0

        )

    )

    expect_true(

        result$metadata$preserved_values_verified

    )

    expect_true(

        result$metadata$constraints_satisfied

    )

})


###### 60.4. Prohibited Preserved Variable Repair ####

test_that("Constraint repair cannot target preserved original variables", {

    data = public_generation_test_data()

    expect_error(

        anonymise(

            data = data,

            variables = setdiff(

                names(data),

                "income"

            ),

            preserve = "income",

            constraint_rules = list(

                structural_zero = list(

                    type = "conditional",

                    when = "employed",

                    equals = FALSE,

                    target = "income",

                    value = 0,

                    repair = TRUE

                )

            ),

            generate = TRUE,

            warn = FALSE

        ),

        "ANON-G013"

    )

})


###### 60.5. Constraint Failure Protection ####

test_that("Impossible constraints cannot release invalid observations", {

    data = public_generation_test_data()

    result = anonymise(

        data = data,

        n = 50,

        method = "independent",

        constraints = list(

            income = list(min = 1e9)

        ),

        constraint_config = list(

            max_batches = 2L,

            on_failure = "failed"

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_null(

        result$data

    )

    expect_identical(

        result$generation$status,

        "failed"

    )

    expect_false(

        result$metadata$constraints_satisfied

    )

    expect_false(

        result$metadata$generation_complete

    )

    expect_false(

        result$metadata$export_eligible

    )

})


###### 60.6. Constraint Failure Error Behaviour ####

test_that("Constraint enforcement respects explicit error behaviour", {

    data = public_generation_test_data()

    expect_error(

        anonymise(

            data = data,

            n = 50,

            method = "independent",

            constraints = list(

                income = list(min = 1e9)

            ),

            constraint_config = list(

                max_batches = 2L,

                on_failure = "error"

            ),

            generate = TRUE,

            seed = 123,

            warn = FALSE

        ),

        "ANON-G014"

    )

})


###### 60.7. Post-Missingness Constraint Assessment ####

test_that("Unknown constraint checks are not reported as satisfied", {

    data = public_generation_test_data()

    data$income[1:90] = NA_real_

    result = anonymise(

        data = data,

        n = 300,

        method = "independent",

        missing_method = "independent",

        constraints = list(

            income = list(min = 0)

        ),

        constraint_config = list(

            missing = "ignore"

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_true(

        result$metadata$constraints_reassessed_after_missingness

    )

    expect_gt(

        result$metadata$constraint_unknown_checks,

        0

    )

    expect_equal(

        result$metadata$constraint_violated_checks,

        0

    )

    expect_false(

        result$metadata$constraint_assessment_complete

    )

    expect_false(

        result$metadata$constraints_satisfied

    )

    expect_true(

        result$metadata$constraints_accepted_under_policy

    )

    expect_identical(

        result$metadata$constraint_generation_status,

        "partially_assessed"

    )

})


###### 60.8. Excluded Variable Constraint Protection ####

test_that("Constraints cannot reference excluded variables", {

    data = public_generation_test_data()

    expect_error(

        anonymise(

            data = data,

            exclude = "income",

            constraints = list(

                income = list(min = 0)

            ),

            generate = TRUE,

            warn = FALSE

        ),

        "ANON-G013"

    )

})


###### 60.9. Constraint Generation Reproducibility ####

test_that("Public constraint generation is reproducible", {

    data = public_generation_test_data()

    execute = function() {

        anonymise(

            data = data,

            n = 150,

            method = "independent",

            constraints = list(

                income = list(

                    min = 25000,

                    max = 45000

                )

            ),

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

    }

    first = execute()

    second = execute()

    expect_identical(

        first$data,

        second$data

    )

    expect_identical(

        first$generation$diagnostics$constraint_generation,

        second$generation$diagnostics$constraint_generation

    )

})


#### 61. Final Public Dataset Structure Validation ####

###### 61.1. Complete Generated Dataset Validation ####

test_that("Complete public datasets receive final structure validation", {

    data = public_generation_test_data()

    result = anonymise(

        data = data,

        n = 150,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics =

        result$generation$diagnostics$final_structure

    expect_identical(

        diagnostics$status,

        "validated"

    )

    expect_true(diagnostics$performed)

    expect_true(diagnostics$valid)

    expect_true(diagnostics$complete)

    expect_true(diagnostics$sample_size_valid)

    expect_true(diagnostics$column_order_valid)

    expect_true(diagnostics$variable_structure_valid)

    expect_true(diagnostics$selection_valid)

    expect_true(diagnostics$row_names_valid)

    expect_true(

        result$metadata$final_structure_validated

    )

    expect_true(

        result$metadata$final_structure_complete

    )

    expect_true(

        all(diagnostics$variables$valid)

    )

    expect_false(

        diagnostics$source_indices_retained

    )

})


###### 61.2. Selective Dataset Structure Validation ####

test_that("Final validation verifies all selective dataset components", {

    data = public_generation_test_data()

    data$id = seq_len(nrow(data))

    result = anonymise(

        data = data,

        variables = c(
            "height",
            "children"
        ),

        preserve = "gender",

        exclude = "employed",

        transform = list(

            income = list(

                method = "generalise",

                width = 1000

            ),

            id = "synthetic_id"

        ),

        n = 150,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics =

        result$generation$diagnostics$final_structure

    expect_true(diagnostics$valid)

    expect_true(diagnostics$complete)

    expect_true(

        diagnostics$excluded_protection_satisfied

    )

    expect_true(

        diagnostics$preserved_components_verified

    )

    expect_true(

        diagnostics$transformed_components_verified

    )

    expect_true(

        diagnostics$replaced_components_verified

    )

    expect_false(

        "employed" %in% names(result$data)

    )

    expect_true(

        result$metadata$final_preservation_verified

    )

    expect_true(

        result$metadata$final_transformation_verified

    )

    expect_true(

        result$metadata$final_replacement_verified

    )

    expect_equal(

        anyDuplicated(result$data$id),

        0

    )

})


###### 61.3. Partial Dataset Structure Validation ####

test_that("Structurally valid partial datasets are not classified as complete", {

    data = public_generation_test_data()

    data$id = seq_len(nrow(data))

    result = anonymise(

        data = data,

        types = list(

            id = "identifier"

        ),

        n = 150,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics =

        result$generation$diagnostics$final_structure

    expect_identical(

        result$generation$status,

        "partially_generated"

    )

    expect_identical(

        diagnostics$status,

        "partially_validated"

    )

    expect_true(diagnostics$valid)

    expect_false(diagnostics$complete)

    expect_true(

        "id" %in% diagnostics$omitted

    )

    expect_false(

        result$metadata$generation_complete

    )

    expect_false(

        result$metadata$final_structure_complete

    )

})


###### 61.4. Unavailable Dataset Structure Validation ####

test_that("Unavailable datasets do not claim final structure validation", {

    data = data.frame(

        id = seq_len(100)

    )

    result = anonymise(

        data = data,

        types = list(

            id = "identifier"

        ),

        n = 100,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics =

        result$generation$diagnostics$final_structure

    expect_null(result$data)

    expect_identical(

        diagnostics$status,

        "unavailable"

    )

    expect_false(diagnostics$available)

    expect_false(diagnostics$valid)

    expect_false(diagnostics$complete)

    expect_true(

        diagnostics$generation_status_consistent

    )

    expect_false(

        result$metadata$final_structure_validated

    )

})


###### 61.5. Corrupted Dataset Protection ####

test_that("Final structure validation rejects corrupted column ordering", {

    data = public_generation_test_data()

    result = anonymise(

        data = data,

        n = 100,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    selection = .anon_resolve_selection(

        data = data,

        warn = FALSE

    )

    corrupted = list(

        data = result$data[

            ,

            rev(names(result$data)),

            drop = FALSE

        ],

        generation = result$generation

    )

    expect_error(

        .anon_integrate_public_final_structure(

            result = corrupted,

            original = data,

            selection = selection,

            n = 100

        ),

        "ANON-G014"

    )

})


###### 61.6. Final Constraint Policy Validation ####

test_that("Final structure validation respects the configured constraint policy", {

    data = public_generation_test_data()

    data$income[1:90] = NA_real_

    result = anonymise(

        data = data,

        n = 300,

        method = "independent",

        missing_method = "independent",

        constraints = list(

            income = list(min = 0)

        ),

        constraint_config = list(

            missing = "ignore"

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    diagnostics =

        result$generation$diagnostics$final_structure

    expect_true(diagnostics$valid)

    expect_true(

        diagnostics$constraint_policy_satisfied

    )

    expect_false(

        diagnostics$constraint_assessment_complete

    )

    expect_false(

        result$metadata$constraints_satisfied

    )

    expect_true(

        result$metadata$final_structure_validated

    )

})


#### 62. Comprehensive Public Generation Integration ####

###### 62.1. Combined Selective Generation ####

test_that("Public generation integrates all selection actions", {

    data = public_generation_test_data()

    data$salary = ifelse(

        data$gender == "A",

        1050.5,

        2050.5

    )

    data$id = paste0(

        "SYN-",

        seq_len(nrow(data))

    )

    data$excluded_value = rep(

        c("X", "Y"),

        length.out = nrow(data)

    )

    original = data

    result = anonymise(

        data = data,

        n = 180,

        variables = c(
            "income",
            "height",
            "children",
            "employed"
        ),

        preserve = "gender",

        exclude = "excluded_value",

        transform = list(

            salary = list(

                method = "round",

                digits = -2

            ),

            id = list(

                method = "synthetic_id"

            )

        ),

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_equal(

        nrow(result$data),

        180

    )

    expect_identical(

        names(result$data),

        setdiff(

            names(data),

            "excluded_value"

        )

    )

    expect_false(

        "excluded_value" %in% names(result$data)

    )

    expect_identical(

        levels(result$data$gender),

        levels(data$gender)

    )

    expect_equal(

        result$data$salary,

        ifelse(

            result$data$gender == "A",

            1100,

            2100

        )

    )

    expect_type(

        result$data$id,

        "character"

    )

    expect_equal(

        length(unique(result$data$id)),

        180

    )

    expect_false(

        any(result$data$id %in% data$id)

    )

    expect_equal(

        result$metadata$p_transformed,

        2

    )

    expect_true(

        result$generation$diagnostics$final_structure$valid

    )

    expect_true(

        result$generation$diagnostics$final_structure$complete

    )

    expect_identical(

        data,

        original

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 62.2. Conditional Generation and Preservation ####

test_that("Conditional generation preserves group alignment", {

    data = public_generation_test_data()

    data = data[

        ,

        c("gender", "income"),

        drop = FALSE

    ]

    data$income =

        data$income +

        ifelse(

            data$gender == "B",

            50000,

            0

        )

    original = data

    result = anonymise(

        data = data,

        n = 200,

        variables = "income",

        preserve = "gender",

        method = "conditional",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_equal(

        nrow(result$data),

        200

    )

    expect_identical(

        names(result$data),

        names(data)

    )

    expect_identical(

        levels(result$data$gender),

        levels(data$gender)

    )

    group_means = tapply(

        result$data$income,

        result$data$gender,

        mean,

        na.rm = TRUE

    )

    expect_true(

        all(is.finite(group_means))

    )

    expect_gt(

        unname(group_means["B"]),

        unname(group_means["A"])

    )

    expect_true(

        result$generation$diagnostics$final_structure$valid

    )

    expect_true(

        result$generation$diagnostics$final_structure$complete

    )

    expect_identical(

        data,

        original

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 62.3. Independent Missingness and Variable Selection ####

test_that("Independent missingness respects variable selection", {

    data = public_generation_test_data()

    missing_rows = seq(

        from = 1,

        to = nrow(data),

        by = 3

    )

    data$income[missing_rows] = NA_real_

    original = data

    result = anonymise(

        data = data,

        n = 180,

        variables = c(
            "income",
            "children",
            "employed"
        ),

        preserve = "gender",

        exclude = "height",

        method = "independent",

        missing_method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_equal(

        nrow(result$data),

        180

    )

    expect_true(

        anyNA(result$data$income)

    )

    expect_false(

        all(is.na(result$data$income))

    )

    expect_false(

        anyNA(result$data$gender)

    )

    expect_false(

        anyNA(result$data$children)

    )

    expect_false(

        anyNA(result$data$employed)

    )

    expect_false(

        "height" %in% names(result$data)

    )

    expect_true(

        result$generation$diagnostics$missingness_generated

    )

    expect_true(

        result$generation$diagnostics$final_structure$valid

    )

    expect_identical(

        data,

        original

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 62.4. Joint Missingness and Final Structure ####

test_that("Joint missingness preserves shared missingness patterns", {

    data = public_generation_test_data()

    missing_rows = seq(

        from = 1,

        to = nrow(data),

        by = 3

    )

    data$income[missing_rows] = NA_real_

    data$height[missing_rows] = NA_real_

    original = data

    result = anonymise(

        data = data,

        n = 200,

        method = "independent",

        missing_method = "joint",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_equal(

        nrow(result$data),

        200

    )

    expect_identical(

        is.na(result$data$income),

        is.na(result$data$height)

    )

    expect_true(

        anyNA(result$data$income)

    )

    expect_false(

        all(is.na(result$data$income))

    )

    expect_false(

        anyNA(result$data$gender)

    )

    expect_false(

        anyNA(result$data$children)

    )

    expect_false(

        anyNA(result$data$employed)

    )

    expect_true(

        result$generation$diagnostics$final_structure$valid

    )

    expect_true(

        result$generation$diagnostics$final_structure$complete

    )

    expect_identical(

        data,

        original

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 62.5. Conditional Missingness and Synthetic Predictors ####

test_that("Conditional missingness integrates synthetic predictors", {

    data = public_generation_test_data()

    employed_rows = which(data$employed)

    missing_rows = employed_rows[

        seq(

            from = 1,

            to = length(employed_rows),

            by = 2

        )

    ]

    data$income[missing_rows] = NA_real_

    original = data

    result = anonymise(

        data = data,

        n = 300,

        method = "independent",

        missing_method = "conditional",

        missing_predictors = list(

            income = "employed"

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_equal(

        nrow(result$data),

        300

    )

    expect_true(

        anyNA(result$data$income)

    )

    expect_false(

        all(is.na(result$data$income))

    )

    expect_false(

        anyNA(result$data$employed)

    )

    expect_type(

        result$data$employed,

        "logical"

    )

    expect_true(

        result$generation$diagnostics$missingness_generated

    )

    expect_true(

        result$generation$diagnostics$final_structure$valid

    )

    expect_identical(

        data,

        original

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 62.6. Compositional Generation and Missingness ####

test_that("Compositional missingness preserves valid totals", {

    set.seed(123)

    share_a = runif(

        300,

        min = 0.1,

        max = 0.8

    )

    share_b = (1 - share_a) * runif(

        300,

        min = 0.1,

        max = 0.9

    )

    data = data.frame(

        share_a = share_a,

        share_b = share_b,

        share_c = 1 - share_a - share_b

    )

    missing_rows = seq(

        from = 1,

        to = nrow(data),

        by = 4

    )

    data[missing_rows, ] = NA_real_

    original = data

    result = anonymise(

        data = data,

        n = 200,

        method = "independent",

        compositions = list(

            shares = c(
                "share_a",
                "share_b",
                "share_c"
            )

        ),

        totals = 1,

        missing_method = "joint",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_equal(

        nrow(result$data),

        200

    )

    missing_counts = rowSums(

        is.na(result$data)

    )

    expect_true(

        all(missing_counts %in% c(0, 3))

    )

    expect_true(

        any(missing_counts == 3)

    )

    expect_true(

        any(missing_counts == 0)

    )

    observed = result$data[

        missing_counts == 0,

        ,

        drop = FALSE

    ]

    expect_true(

        all(as.matrix(observed) >= 0)

    )

    expect_equal(

        unname(rowSums(observed)),

        rep(1, nrow(observed)),

        tolerance = 1e-8

    )

    expect_true(

        result$generation$diagnostics$final_structure$valid

    )

    expect_true(

        result$generation$diagnostics$final_structure$complete

    )

    expect_identical(

        data,

        original

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 62.7. Structural Constraint Integration ####

test_that("Structural constraints remain satisfied in the final dataset", {

    data = public_generation_test_data()

    original = data

    result = anonymise(

        data = data,

        n = 200,

        method = "independent",

        constraints = list(

            children = list(

                min = 0,

                max = 4,

                integer = TRUE

            ),

            income = list(

                min = 0

            )

        ),

        missing_method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_equal(

        nrow(result$data),

        200

    )

    expect_true(

        all(result$data$children >= 0)

    )

    expect_true(

        all(result$data$children <= 4)

    )

    expect_true(

        all(

            result$data$children ==

                floor(result$data$children)

        )

    )

    expect_true(

        all(result$data$income >= 0)

    )

    expect_true(

        result$generation$diagnostics$constraints_enforced

    )

    expect_true(

        result$generation$diagnostics$final_structure$valid

    )

    expect_true(

        result$generation$diagnostics$final_structure$complete

    )

    expect_identical(

        data,

        original

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 62.8. Structural Constraint Failure ####

test_that("Unsatisfiable constraints prevent successful generation", {

    data = data.frame(

        value_a = rep(2.5, 100),

        value_b = rep(3.5, 100)

    )

    original = data

    result = anonymise(

        data = data,

        n = 100,

        method = "independent",

        constraint_rules = list(

            impossible_total = list(

                type = "sum",

                components = c(
                    "value_a",
                    "value_b"
                ),

                total = 1,

                repair = FALSE

            )

        ),

        constraint_config = list(

            max_batches = 1L,

            on_failure = "failed"

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$status,

        "failed"

    )

    expect_null(

        result$data

    )

    expect_false(

        result$metadata$generation_complete

    )

    expect_false(

        result$metadata$final_structure_complete

    )

    expect_false(

        result$metadata$export_eligible

    )

    expect_identical(

        data,

        original

    )

})


###### 62.9. Partial Generation and Identifier Protection ####

test_that("Partial generation maintains identifier protection", {

    data = public_generation_test_data()

    data$id = seq_len(nrow(data))

    original = data

    result = anonymise(

        data = data,

        n = 200,

        types = list(

            id = "identifier"

        ),

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$status,

        "partially_generated"

    )

    expect_equal(

        nrow(result$data),

        200

    )

    expect_false(

        "id" %in% names(result$data)

    )

    expect_identical(

        names(result$data),

        setdiff(names(data), "id")

    )

    expect_true(

        result$generation$diagnostics$final_structure$valid

    )

    expect_false(

        result$generation$diagnostics$final_structure$complete

    )

    expect_false(

        result$metadata$generation_complete

    )

    expect_false(

        result$metadata$export_eligible

    )

    expect_identical(

        data,

        original

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 62.10. Incompatible Generation Specifications ####

test_that("Incompatible generation specifications are rejected", {

    data = public_generation_test_data()

    original = data

    expect_error(

        anonymise(

            data = data,

            n = nrow(data) + 1L,

            preserve = "gender",

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        ),

        class = "anonymiser_error"

    )

    expect_error(

        anonymise(

            data = data,

            n = 100,

            preserve = "gender",

            missing_method = "conditional",

            missing_predictors = list(

                income = "gender"

            ),

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        ),

        class = "anonymiser_error"

    )

    expect_error(

        anonymise(

            data = data,

            n = 100,

            variables = "income",

            exclude = "income",

            method = "independent",

            generate = TRUE,

            seed = 123,

            warn = FALSE

        ),

        class = "anonymiser_error"

    )

    expect_identical(

        data,

        original

    )

})


###### 62.11. Complete Generation Reproducibility ####

test_that("Integrated generation is reproducible and preserves RNG state", {

    data = public_generation_test_data()

    data$income[seq(1, nrow(data), by = 4)] = NA_real_

    original = data

    set.seed(987)

    original_rng = .Random.seed

    original_rng_kind = RNGkind()

    execute = function() {

        anonymise(

            data = data,

            n = 180,

            preserve = "gender",

            transform = list(

                height = list(

                    method = "round",

                    digits = 0

                )

            ),

            method = "independent",

            missing_method = "joint",

            constraints = list(

                children = list(

                    min = 0,

                    integer = TRUE

                )

            ),

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

    }

    first = execute()

    expect_identical(

        .Random.seed,

        original_rng

    )

    expect_identical(

        RNGkind(),

        original_rng_kind

    )

    second = execute()

    expect_identical(

        .Random.seed,

        original_rng

    )

    expect_identical(

        RNGkind(),

        original_rng_kind

    )

    expect_identical(

        first$data,

        second$data

    )

    expect_identical(

        first$generation$status,

        second$generation$status

    )

    expect_identical(

        first$generation$status,

        "generated"

    )

    expect_true(

        first$generation$diagnostics$final_structure$valid

    )

    expect_true(

        second$generation$diagnostics$final_structure$valid

    )

    expect_identical(

        data,

        original

    )

    expect_true(

        .anon_validate_generated_result(first)

    )

    expect_true(

        .anon_validate_generated_result(second)

    )

})


#### 63. Automatic Statistical Utility Assessment ####

###### 63.1. Automatic Utility Integration ####

test_that("Public generation automatically assesses statistical utility", {

    data = public_generation_test_data()

    result = anonymise(

        data = data,

        n = 200,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_true(

        result$utility$performed

    )

    expect_true(

        result$utility$requested

    )

    expect_s3_class(

        result$utility$univariate$variables,

        "data.frame"

    )

    expect_true(

        is.list(result$utility$distributional)

    )

    expect_true(

        is.list(result$utility$multivariate)

    )

    expect_true(

        is.list(result$utility$missing_dependence)

    )

    expect_s3_class(

        result$utility$missingness,

        "data.frame"

    )

    expect_true(

        .anon_public_utility_score_available(

            result$utility$overall

        )

    )

    expect_equal(

        result$utility$diagnostics$variable_coverage,

        1

    )

    expect_true(

        result$generation$utility$performed

    )

    expect_true(

        result$metadata$utility_score_available

    )

    expect_equal(

        result$metadata$utility_score,

        result$utility$overall$score

    )

    expect_false(

        result$privacy$assessment_complete

    )

    expect_false(

        result$metadata$export_eligible

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 63.2. Existing Statistical Utility Engine Integration ####

test_that("Public utility agrees with the existing statistical utility engine", {

    data = public_generation_test_data()

    result = anonymise(

        data = data,

        n = 200,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    direct = .anon_assess_statistical_utility(

        original = data,

        synthetic = result$data,

        distribution_config =

            .anon_utility_distribution_config(

                allow_partial_score = TRUE

            )

    )

    expect_equal(

        result$utility$overall$score,

        direct$overall$score

    )

    expect_equal(

        result$utility$overall$components,

        direct$overall$components

    )

    expect_equal(

        result$utility$univariate$summary,

        direct$univariate$summary

    )

})


###### 63.3. Explicit Utility Disabling ####

test_that("Automatic statistical utility may be disabled", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 100,

        method = "independent",

        assess_utility = FALSE,

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_identical(

        result$utility$status,

        "disabled"

    )

    expect_false(

        result$utility$performed

    )

    expect_false(

        result$metadata$utility_assessment_complete

    )

    expect_false(

        result$metadata$utility_score_available

    )

    expect_null(

        result$utility$overall

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 63.4. Custom Utility Weights ####

test_that("Public utility supports custom component weights", {

    weights = c(

        distributional = 0.30,

        dependence = 0.50,

        missingness = 0.10,

        missing_dependence = 0.10

    )

    result = anonymise(

        data = public_generation_test_data(),

        n = 200,

        method = "independent",

        utility_weights = weights,

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    components = result$utility$overall$components

    expect_equal(

        result$specification$utility_weights,

        weights

    )

    expect_equal(

        components$weight,

        unname(weights[components$component])

    )

    expect_true(

        result$utility$performed

    )

})


###### 63.5. Selective Utility Assessment ####

test_that("Utility assessment supports a restricted variable scope", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 200,

        method = "independent",

        utility_variables = "income",

        utility_allow_partial = TRUE,

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$utility$diagnostics$requested,

        "income"

    )

    expect_identical(

        result$utility$diagnostics$compared,

        "income"

    )

    expect_equal(

        result$utility$diagnostics$variable_coverage,

        1

    )

    expect_identical(

        result$utility$overall$status,

        "partial"

    )

    expect_false(

        result$utility$assessment_complete

    )

    expect_true(

        result$metadata$utility_score_available

    )

    expect_gt(

        ncol(result$data),

        1

    )

})


###### 63.6. Strict Utility Assessment ####

test_that("Strict utility assessment rejects incomplete overall scores", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 200,

        method = "independent",

        utility_variables = "income",

        utility_allow_partial = FALSE,

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_true(

        result$utility$performed

    )

    expect_false(

        result$utility$assessment_complete

    )

    expect_false(

        result$metadata$utility_score_available

    )

    expect_true(

        is.na(result$utility$overall$score)

    )

    expect_identical(

        result$generation$status,

        "generated"

    )

})


###### 63.7. Partial Generation Utility Assessment ####

test_that("Utility assessment records incomplete generation coverage", {

    data = public_generation_test_data()

    data$id = seq_len(nrow(data))

    result = anonymise(

        data = data,

        n = 200,

        types = list(

            id = "identifier"

        ),

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$status,

        "partially_generated"

    )

    expect_true(

        result$utility$performed

    )

    expect_true(

        "id" %in% result$utility$diagnostics$omitted

    )

    expect_false(

        "id" %in% result$utility$diagnostics$compared

    )

    expect_lt(

        result$utility$diagnostics$variable_coverage,

        1

    )

    expect_false(

        result$utility$assessment_complete

    )

    expect_identical(

        result$utility$overall$status,

        "partial"

    )

    expect_false(

        result$metadata$export_eligible

    )

})


###### 63.8. Unavailable Public Utility Assessment ####

test_that("Unavailable generation prevents statistical utility assessment", {

    data = data.frame(

        id = 1:100

    )

    result = anonymise(

        data = data,

        types = list(

            id = "identifier"

        ),

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_null(

        result$data

    )

    expect_identical(

        result$utility$status,

        "unavailable"

    )

    expect_false(

        result$utility$performed

    )

    expect_false(

        result$utility$assessment_complete

    )

    expect_false(

        result$metadata$utility_score_available

    )

    expect_null(

        result$utility$overall

    )

})


###### 63.9. Default Selective Generation Utility Scope ####

test_that("Preserved variables do not inflate default synthetic utility", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 200,

        preserve = "gender",

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_false(

        "gender" %in% result$utility$diagnostics$requested

    )

    expect_false(

        "gender" %in% result$utility$diagnostics$compared

    )

    expect_true(

        "gender" %in% names(result$data)

    )

    expect_identical(

        result$utility$diagnostics$scope,

        "synthetic"

    )

})


###### 63.10. Explicit Preserved Variable Utility ####

test_that("Preserved variables may contribute to explicit utility assessment", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 200,

        preserve = "gender",

        utility_variables = c("income", "gender"),

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$utility$diagnostics$requested,

        c("income", "gender")

    )

    expect_setequal(

        result$utility$diagnostics$compared,

        c("income", "gender")

    )

    expect_identical(

        result$utility$diagnostics$scope,

        "synthetic_and_preserved"

    )

    expect_true(

        result$utility$performed

    )

})


###### 63.11. Utility Assessment RNG Isolation ####

test_that("Automatic utility does not alter synthetic generation or RNG state", {

    data = public_generation_test_data()

    original = data

    set.seed(987)

    original_rng = .Random.seed

    assessed = anonymise(

        data = data,

        n = 100,

        method = "independent",

        assess_utility = TRUE,

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        .Random.seed,

        original_rng

    )

    unassessed = anonymise(

        data = data,

        n = 100,

        method = "independent",

        assess_utility = FALSE,

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        assessed$data,

        unassessed$data

    )

    expect_identical(

        .Random.seed,

        original_rng

    )

    expect_identical(

        data,

        original

    )

    expect_true(

        assessed$utility$performed

    )

    expect_false(

        unassessed$utility$performed

    )

})


#### 64. Automatic Econometric Utility Assessment ####

###### 64.1. Optional Econometric Utility ####

test_that("Econometric utility is not requested by default", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 100,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_null(

        result$utility$analytical

    )

    expect_false(

        result$metadata$analytical_utility_requested

    )

    expect_false(

        result$metadata$analytical_utility_performed

    )

    expect_identical(

        result$metadata$analytical_utility_status,

        "not_requested"

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 64.2. Linear Regression Utility ####

test_that("Public utility supports linear regression comparisons", {

    skip_if_not_installed("EconR")

    data = public_generation_test_data()

    result = anonymise(

        data = data,

        n = 200,

        method = "independent",

        utility_models = list(

            income_model = list(

                formula = income ~ children + gender,

                model = "lm"

            )

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    analytical = result$utility$analytical

    model = analytical$models$income_model

    expect_true(

        analytical$performed

    )

    expect_identical(

        analytical$status,

        "assessed"

    )

    expect_identical(

        model$model,

        "lm"

    )

    expect_identical(

        model$status,

        "compared"

    )

    expect_s3_class(

        model$coefficients,

        "data.frame"

    )

    expect_true(

        all(

            c(

                "original_estimate",

                "synthetic_estimate",

                "original_std_error",

                "synthetic_std_error",

                "original_conf_low",

                "original_conf_high",

                "synthetic_conf_low",

                "synthetic_conf_high"

            ) %in% names(model$coefficients)

        )

    )

    expect_equal(

        model$coefficient_coverage,

        1

    )

    expect_false(

        model$original_model_retained

    )

    expect_false(

        model$synthetic_model_retained

    )

    expect_true(

        result$metadata$analytical_utility_complete

    )

    expect_false(

        result$metadata$export_eligible

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 64.3. Binary Econometric Utility ####

test_that("Public utility supports logit and probit comparisons", {

    skip_if_not_installed("EconR")

    result = anonymise(

        data = public_generation_test_data(),

        n = 200,

        method = "independent",

        utility_models = list(

            logistic_model = list(

                formula = employed ~ children + gender,

                model = "logit"

            ),

            probit_model = list(

                formula = employed ~ children + gender,

                model = "probit"

            )

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    analytical = result$utility$analytical

    expect_equal(

        analytical$summary$n_requested,

        2

    )

    expect_equal(

        analytical$summary$n_compared,

        2

    )

    expect_identical(

        analytical$models$logistic_model$status,

        "compared"

    )

    expect_identical(

        analytical$models$probit_model$status,

        "compared"

    )

    expect_true(

        analytical$assessment_complete

    )

    expect_equal(

        analytical$summary$model_coverage,

        1

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 64.4. Predictive Analytical Utility ####

test_that("Public analytical utility integrates predictive diagnostics", {

    skip_if_not_installed("EconR")

    result = anonymise(

        data = public_generation_test_data(),

        n = 200,

        method = "independent",

        utility_models = list(

            income_model = list(

                formula = income ~ children,

                model = "lm"

            )

        ),

        utility_analytical_config = list(

            conf_level = 0.95,

            min_complete = 30,

            assess_prediction = TRUE

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    model = result$utility$analytical$models$income_model

    expect_identical(

        model$status,

        "compared"

    )

    expect_false(

        is.null(model$prediction)

    )

    expect_false(

        is.null(model$sample)

    )

    expect_true(

        result$utility$analytical$performed

    )

    expect_false(

        result$privacy$assessment_complete

    )

})


###### 64.5. Independent Econometric Model Failures ####

test_that("An unsuccessful econometric model does not invalidate other models", {

    skip_if_not_installed("EconR")

    data = public_generation_test_data()

    data$missing_predictor = rep(

        NA_real_,

        nrow(data)

    )

    result = anonymise(

        data = data,

        n = 200,

        method = "independent",

        assess_utility = FALSE,

        utility_models = list(

            available_model = list(

                formula = income ~ children,

                model = "lm"

            ),

            unavailable_model = list(

                formula = income ~ missing_predictor,

                model = "lm"

            )

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    analytical = result$utility$analytical

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_identical(

        analytical$status,

        "partially_assessed"

    )

    expect_identical(

        analytical$models$available_model$status,

        "compared"

    )

    expect_true(

        analytical$models$unavailable_model$status %in%

            c("failed", "unavailable")

    )

    expect_equal(

        analytical$summary$n_requested,

        2

    )

    expect_equal(

        analytical$summary$n_compared,

        1

    )

    expect_equal(

        analytical$summary$model_coverage,

        0.5

    )

    expect_false(

        analytical$assessment_complete

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 64.6. Separate Statistical and Econometric Utility ####

test_that("Econometric utility does not modify statistical utility scores", {

    skip_if_not_installed("EconR")

    data = public_generation_test_data()

    statistical = anonymise(

        data = data,

        n = 200,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    analytical = anonymise(

        data = data,

        n = 200,

        method = "independent",

        utility_models = list(

            income_model = list(

                formula = income ~ children,

                model = "lm"

            )

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        statistical$data,

        analytical$data

    )

    expect_equal(

        statistical$utility$overall$score,

        analytical$utility$overall$score

    )

    expect_equal(

        statistical$utility$overall$components,

        analytical$utility$overall$components

    )

    expect_null(

        statistical$utility$analytical

    )

    expect_true(

        analytical$utility$analytical$performed

    )

})


###### 64.7. Analytical Utility Without Statistical Assessment ####

test_that("Explicit econometric utility may be assessed independently", {

    skip_if_not_installed("EconR")

    result = anonymise(

        data = public_generation_test_data(),

        n = 200,

        method = "independent",

        assess_utility = FALSE,

        utility_models = list(

            income_model = list(

                formula = income ~ children,

                model = "lm"

            )

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$utility$status,

        "disabled"

    )

    expect_false(

        result$utility$performed

    )

    expect_null(

        result$utility$overall

    )

    expect_true(

        result$utility$analytical$performed

    )

    expect_true(

        result$metadata$analytical_utility_performed

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 64.8. Analytical Utility Privacy Boundaries ####

test_that("Public analytical utility does not retain fitted model objects", {

    skip_if_not_installed("EconR")

    result = anonymise(

        data = public_generation_test_data(),

        n = 200,

        method = "independent",

        utility_models = list(

            income_model = list(

                formula = income ~ children,

                model = "lm"

            )

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    analytical = result$utility$analytical

    expect_false(

        analytical$privacy$original_models_retained

    )

    expect_false(

        analytical$privacy$synthetic_models_retained

    )

    expect_false(

        analytical$privacy$original_records_retained

    )

    expect_true(

        analytical$privacy$local_only

    )

    expect_type(

        result$specification$utility_models$

            income_model$formula,

        "character"

    )

    expect_null(

        result$generation$models

    )

    expect_false(

        result$metadata$privacy_assessment_complete

    )

    expect_false(

        result$metadata$export_eligible

    )

})


###### 64.9. Analytical Utility Reproducibility ####

test_that("Econometric utility preserves original data and RNG state", {

    skip_if_not_installed("EconR")

    data = public_generation_test_data()

    original = data

    set.seed(987)

    original_rng = .Random.seed

    execute = function() {

        anonymise(

            data = data,

            n = 200,

            method = "independent",

            utility_models = list(

                income_model = list(

                    formula = income ~ children,

                    model = "lm"

                )

            ),

            generate = TRUE,

            seed = 123,

            warn = FALSE

        )

    }

    first = execute()

    expect_identical(

        .Random.seed,

        original_rng

    )

    second = execute()

    expect_identical(

        .Random.seed,

        original_rng

    )

    expect_identical(

        first$data,

        second$data

    )

    expect_equal(

        first$utility$analytical$models$income_model$

            coefficients,

        second$utility$analytical$models$income_model$

            coefficients

    )

    expect_identical(

        data,

        original

    )

})


#### 65. Automatic Integrated Privacy Assessment ####

###### 65.1. Automatic Privacy Integration ####

test_that("Public generation automatically assesses disclosure risk", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 100,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_true(

        result$privacy$requested

    )

    expect_true(

        result$privacy$performed

    )

    expect_true(

        is.list(result$privacy$integrated)

    )

    expect_true(

        is.list(result$privacy$integrated$record)

    )

    expect_identical(

        result$privacy$status,

        "partially_assessed"

    )

    expect_true(

        result$generation$disclosure$performed

    )

    expect_true(

        result$metadata$privacy_assessment_performed

    )

    expect_false(

        result$metadata$privacy_assessment_complete

    )

    expect_false(

        result$metadata$export_eligible

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 65.2. Record-Level Disclosure Integration ####

test_that("Public privacy integrates existing record disclosure diagnostics", {

    data = public_generation_test_data()

    result = anonymise(

        data = data,

        n = 100,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    record = result$privacy$integrated$record

    expect_false(

        is.null(record$exact_matches)

    )

    expect_false(

        is.null(record$duplicates)

    )

    expect_false(

        is.null(record$dcr)

    )

    expect_false(

        is.null(record$nndr)

    )

    expect_false(

        is.null(record$coverage)

    )

    expect_true(

        result$generation$disclosure$record_level_assessed

    )

    expect_false(

        result$metadata$export_eligible

    )

})


###### 65.3. Identity and Attribute Disclosure ####

test_that("Public privacy integrates specified disclosure roles", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 100,

        method = "independent",

        quasi_identifiers = "gender",

        sensitive = c("income", "employed"),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    identity = result$privacy$integrated$identity

    expect_true(

        result$privacy$performed

    )

    expect_true(

        result$privacy$diagnostics$scope$roles_complete

    )

    expect_identical(

        result$privacy$diagnostics$scope$quasi_identifiers,

        "gender"

    )

    expect_identical(

        result$privacy$diagnostics$scope$sensitive,

        c("income", "employed")

    )

    expect_false(

        is.null(identity$identity$synthetic)

    )

    expect_false(

        is.null(identity$identity$reference_linkage)

    )

    expect_false(

        is.null(

            identity$attributes$employed$synthetic$

                distinct_l_diversity

        )

    )

    expect_false(

        is.null(

            identity$attributes$income$synthetic$t_closeness

        )

    )

    expect_false(

        result$metadata$export_eligible

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 65.4. Configurable Privacy Thresholds ####

test_that("Public privacy thresholds are recorded consistently", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 100,

        method = "independent",

        quasi_identifiers = "gender",

        sensitive = "income",

        privacy_record_config = list(

            dcr_threshold = 0.10

        ),

        privacy_identity_config = list(

            k = 10,

            l = 3,

            t = 0.15

        ),

        privacy_config = list(

            min_assessment_coverage = 0.80

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_equal(

        result$specification$privacy_record_config$dcr_threshold,

        0.10

    )

    expect_equal(

        result$specification$privacy_identity_config$k,

        10

    )

    expect_equal(

        result$specification$privacy_identity_config$l,

        3

    )

    expect_equal(

        result$specification$privacy_config$

            min_assessment_coverage,

        0.80

    )

    expect_true(

        result$privacy$performed

    )

    expect_false(

        result$metadata$export_eligible

    )

})


###### 65.5. Preserved Variable Disclosure ####

test_that("Public privacy derives preserved-variable disclosure roles", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 100,

        preserve = "gender",

        method = "independent",

        quasi_identifiers = "gender",

        sensitive = "income",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$privacy$diagnostics$scope$preserved,

        "gender"

    )

    expect_false(

        is.null(

            result$privacy$integrated$identity$preserved

        )

    )

    expect_true(

        result$privacy$performed

    )

    expect_false(

        result$metadata$export_eligible

    )

})


###### 65.6. Partial Generation and Privacy Coverage ####

test_that("Partial generation cannot imply complete privacy assessment", {

    data = public_generation_test_data()

    data$id = seq_len(nrow(data))

    result = anonymise(

        data = data,

        n = 100,

        types = list(

            id = "identifier"

        ),

        method = "independent",

        quasi_identifiers = "gender",

        sensitive = "income",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$status,

        "partially_generated"

    )

    expect_true(

        "id" %in%

            result$privacy$diagnostics$omitted_variables

    )

    expect_lt(

        result$metadata$privacy_variable_coverage,

        1

    )

    expect_false(

        result$metadata$privacy_output_scope_complete

    )

    expect_false(

        result$privacy$assessment_complete

    )

    expect_false(

        result$metadata$export_eligible

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 65.7. Independent Identifier Assessment ####

test_that("Public privacy integrates independent identifier diagnostics", {

    data = public_generation_test_data()

    data$id = paste0(

        "ID-",

        seq_len(nrow(data))

    )

    result = anonymise(

        data = data,

        n = 100,

        transform = list(

            id = list(

                method = "synthetic_id"

            )

        ),

        method = "independent",

        quasi_identifiers = "gender",

        sensitive = "income",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_true(

        "id" %in% names(result$data)

    )

    expect_false(

        any(result$data$id %in% data$id)

    )

    expect_false(

        is.null(result$privacy$integrated$identifiers)

    )

    expect_true(

        "id" %in%

            result$privacy$diagnostics$scope$transformed

    )

    expect_false(

        "id" %in%

            result$privacy$diagnostics$scope$preserved

    )

    expect_false(

        result$metadata$export_eligible

    )

})


###### 65.8. Explicitly Disabled Privacy Assessment ####

test_that("Integrated privacy assessment may be disabled explicitly", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 100,

        method = "independent",

        assess_privacy = FALSE,

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_identical(

        result$privacy$status,

        "disabled"

    )

    expect_identical(

        result$privacy$assessment,

        "preliminary"

    )

    expect_false(

        result$privacy$performed

    )

    expect_false(

        result$privacy$assessment_complete

    )

    expect_null(

        result$privacy$integrated

    )

    expect_false(

        result$metadata$privacy_assessment_performed

    )

    expect_identical(

        result$warnings,

        result$privacy$warnings

    )

    expect_false(

        result$metadata$export_eligible

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 65.9. Unavailable Privacy Assessment ####

test_that("Unavailable generation prevents integrated privacy assessment", {

    result = anonymise(

        data = data.frame(id = 1:100),

        types = list(

            id = "identifier"

        ),

        generate = TRUE,

        method = "independent",

        seed = 123,

        warn = FALSE

    )

    expect_null(

        result$data

    )

    expect_identical(

        result$privacy$status,

        "unavailable"

    )

    expect_false(

        result$privacy$performed

    )

    expect_false(

        result$privacy$assessment_complete

    )

    expect_null(

        result$privacy$integrated

    )

    expect_false(

        result$metadata$export_eligible

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 65.10. Preliminary Warning Preservation ####

test_that("Integrated privacy preserves preliminary privacy warnings", {

    data = public_generation_test_data()

    planned = anonymise(

        data = data,

        preserve = "gender",

        generate = FALSE,

        seed = 123,

        warn = FALSE

    )

    generated = anonymise(

        data = data,

        n = 100,

        preserve = "gender",

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        generated$warnings,

        planned$warnings

    )

    expect_identical(

        generated$privacy$warnings,

        planned$privacy$warnings

    )

    expect_identical(

        generated$privacy$table,

        planned$privacy$table

    )

    expect_false(

        generated$metadata$export_eligible

    )

})


###### 65.11. Privacy Assessment Reproducibility ####

test_that("Automatic privacy assessment preserves generation and RNG state", {

    data = public_generation_test_data()

    original = data

    set.seed(987)

    original_rng = .Random.seed

    assessed = anonymise(

        data = data,

        n = 100,

        method = "independent",

        quasi_identifiers = "gender",

        sensitive = "income",

        assess_privacy = TRUE,

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        .Random.seed,

        original_rng

    )

    unassessed = anonymise(

        data = data,

        n = 100,

        method = "independent",

        assess_privacy = FALSE,

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        assessed$data,

        unassessed$data

    )

    expect_equal(

        assessed$utility$overall$score,

        unassessed$utility$overall$score

    )

    expect_identical(

        .Random.seed,

        original_rng

    )

    expect_identical(

        data,

        original

    )

    expect_true(

        assessed$privacy$performed

    )

    expect_false(

        unassessed$privacy$performed

    )

    expect_false(

        assessed$metadata$export_eligible

    )

    expect_false(

        unassessed$metadata$export_eligible

    )

})


#### 66. Public Privacy-Utility Trade-Off ####

###### 66.1. Public Utility and Privacy Integration ####

test_that("Public privacy assessment reuses statistical utility results", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 100,

        method = "independent",

        quasi_identifiers = "gender",

        sensitive = "income",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_true(

        result$utility$performed

    )

    expect_true(

        result$privacy$performed

    )

    expect_equal(

        result$privacy$utility$score,

        result$utility$overall$score

    )

    expect_equal(

        result$privacy$integrated$utility$score,

        result$utility$overall$score

    )

    expect_true(

        is.list(result$privacy$tradeoff)

    )

    expect_true(

        is.list(result$privacy$release)

    )

    expect_false(

        result$privacy$tradeoff$utility_can_offset_privacy_risk

    )

    expect_null(

        result$privacy$tradeoff$combined_score

    )

    expect_false(

        result$privacy$release$release_authorised

    )

    expect_false(

        result$metadata$export_eligible

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 66.2. Independent Privacy and Utility Classifications ####

test_that("Complete utility does not imply complete privacy assessment", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 100,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_true(

        result$utility$assessment_complete

    )

    expect_false(

        result$privacy$assessment_complete

    )

    expect_true(

        result$privacy$release$assessment_incomplete

    )

    expect_true(

        result$privacy$release$status %in% c(

            "do_not_release",

            "assessment_incomplete"

        )

    )

    expect_false(

        result$metadata$release_authorised

    )

    expect_false(

        result$metadata$export_eligible

    )

})


###### 66.3. Partial Utility and Threshold Assessment ####

test_that("Partial public utility cannot satisfy release utility thresholds", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 100,

        method = "independent",

        utility_variables = "income",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$utility$overall$status,

        "partial"

    )

    expect_identical(

        result$privacy$utility$status,

        "partial"

    )

    expect_equal(

        result$privacy$utility$score,

        result$utility$overall$score

    )

    expect_true(

        is.na(

            result$privacy$utility$threshold_satisfied

        )

    )

    expect_false(

        result$privacy$release$release_authorised

    )

    expect_false(

        result$metadata$export_eligible

    )

})


###### 66.4. Configurable Utility Thresholds ####

test_that("Privacy-utility assessment uses configured utility thresholds", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 100,

        method = "independent",

        quasi_identifiers = "gender",

        sensitive = "income",

        privacy_config = list(

            min_utility_score = 100

        ),

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_equal(

        result$privacy$utility$threshold,

        100

    )

    expect_equal(

        result$metadata$privacy_utility_threshold,

        100

    )

    if (result$utility$assessment_complete) {

        expect_identical(

            result$privacy$utility$threshold_satisfied,

            result$utility$overall$score >= 100

        )

    } else {

        expect_true(

            is.na(

                result$privacy$utility$threshold_satisfied

            )

        )

    }

    expect_false(

        result$privacy$release$release_authorised

    )

})


###### 66.5. Disabled Privacy Assessment ####

test_that("Disabled privacy cannot authorise release despite available utility", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 100,

        method = "independent",

        assess_privacy = FALSE,

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_true(

        result$utility$performed

    )

    expect_identical(

        result$privacy$status,

        "disabled"

    )

    expect_identical(

        result$privacy$risk_level,

        "undetermined"

    )

    expect_true(

        result$privacy$release$assessment_incomplete

    )

    expect_false(

        result$privacy$release$release_authorised

    )

    expect_false(

        result$metadata$export_eligible

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 66.6. Disabled Statistical Utility Assessment ####

test_that("Privacy assessment remains independent when utility is disabled", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 100,

        method = "independent",

        assess_utility = FALSE,

        quasi_identifiers = "gender",

        sensitive = "income",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_identical(

        result$utility$status,

        "disabled"

    )

    expect_true(

        result$privacy$performed

    )

    expect_identical(

        result$privacy$utility$status,

        "not_assessed"

    )

    expect_true(

        is.na(result$privacy$utility$score)

    )

    expect_false(

        result$privacy$release$release_authorised

    )

    expect_false(

        result$metadata$export_eligible

    )

})


###### 66.7. Privacy and Release Recommendations ####

test_that("Public privacy provides prioritised review recommendations", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 100,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_s3_class(

        result$privacy$recommendations,

        "data.frame"

    )

    expect_s3_class(

        result$privacy$public_recommendations,

        "data.frame"

    )

    expect_gt(

        nrow(result$privacy$public_recommendations),

        0

    )

    expect_identical(

        result$metadata$release_status,

        result$privacy$release$status

    )

    expect_identical(

        result$generation$disclosure$release_status,

        result$privacy$release$status

    )

    expect_true(

        result$metadata$manual_review_required

    )

    expect_false(

        result$metadata$release_authorised

    )

})


###### 66.8. Unavailable Dataset Release Assessment ####

test_that("Unavailable generation prevents external release", {

    result = anonymise(

        data = data.frame(id = 1:100),

        types = list(

            id = "identifier"

        ),

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    expect_null(

        result$data

    )

    expect_identical(

        result$privacy$status,

        "unavailable"

    )

    expect_true(

        result$privacy$release$assessment_incomplete

    )

    expect_true(

        result$privacy$release$blocking

    )

    expect_false(

        result$metadata$release_authorised

    )

    expect_false(

        result$metadata$export_eligible

    )

    expect_true(

        .anon_validate_generated_result(result)

    )

})


###### 66.9. Public Release Integrity Validation ####

test_that("Public result validation rejects unauthorised release claims", {

    result = anonymise(

        data = public_generation_test_data(),

        n = 100,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE

    )

    invalid = result

    invalid$privacy$release$release_authorised = TRUE

    expect_false(

        .anon_validate_public_tradeoff_result(invalid)

    )

    invalid = result

    invalid$privacy$tradeoff$utility_can_offset_privacy_risk = TRUE

    expect_false(

        .anon_validate_public_tradeoff_result(invalid)

    )

    invalid = result

    invalid$metadata$export_eligible = TRUE

    expect_false(

        .anon_validate_public_tradeoff_result(invalid)

    )

    expect_true(

        .anon_validate_public_tradeoff_result(result)

    )

})


#### 67. Public Result Architecture ####

###### 67.1. Public Planning Result Architecture ####

test_that("Public planning returns the standard result architecture", {

    result = anonymise(

        data = public_generation_test_data(),

        generate = FALSE,

        warn = FALSE

    )

    architecture = result$metadata$result_architecture

    expect_s3_class(result, "anonymiser")

    expect_length(names(result), 10L)

    expect_identical(

        names(result),

        AnonymiseR:::.anon_public_result_components()

    )

    expect_null(result$data)

    expect_false(architecture$data_available)

    expect_false(architecture$generation_complete)

    expect_false(architecture$data_export_candidate)

    expect_true(architecture$retention$valid)

    expect_true(architecture$retention$source_copy_checked)

    expect_false(architecture$export_authorised)

})


###### 67.2. Public Generated Result Architecture ####

test_that("Public generation returns consistent result architecture metadata", {

    result = anonymise(

        data = public_generation_test_data(),

        method = "independent",

        generate = TRUE,

        n = 100,

        seed = 123,

        assess_utility = FALSE,

        assess_privacy = FALSE,

        warn = FALSE

    )

    architecture = result$metadata$result_architecture

    expect_s3_class(result, "anonymiser")

    expect_length(names(result), 10L)

    expect_true(architecture$data_available)

    expect_equal(architecture$n_returned, 100L)

    expect_equal(

        architecture$p_returned,

        ncol(result$data)

    )

    expect_identical(

        architecture$returned_variables,

        names(result$data)

    )

    expect_identical(

        architecture$generation_status,

        result$generation$status

    )

    expect_true(architecture$generation_complete)

    expect_true(architecture$reproducibility_available)

    expect_true(architecture$retention$valid)

    expect_true(architecture$retention$source_copy_checked)

    expect_false(architecture$utility_assessment_complete)

    expect_false(architecture$privacy_assessment_complete)

    expect_false(architecture$complete_object_shareable)

    expect_false(architecture$export_authorised)

})


###### 67.3. Public Assessment Architecture ####

test_that("Public result architecture reflects completed assessments without authorising disclosure", {

    result = anonymise(

        data = public_generation_test_data(),

        method = "independent",

        generate = TRUE,

        n = 100,

        seed = 123,

        assess_utility = TRUE,

        assess_privacy = TRUE,

        warn = FALSE

    )

    architecture = result$metadata$result_architecture

    expect_identical(

        architecture$utility_assessment_complete,

        isTRUE(result$metadata$utility_assessment_complete)

    )

    expect_identical(

        architecture$privacy_assessment_complete,

        isTRUE(result$metadata$privacy_assessment_complete)

    )

    expect_identical(

        architecture$release_status,

        result$metadata$release_status

    )

    expect_true(architecture$diagnostics_local_only)

    expect_true(architecture$retention$valid)

    expect_false(architecture$complete_object_shareable)

    expect_false(architecture$export_authorised)

    expect_false(architecture$formal_privacy_guarantee)

})


#### 68. Public Interface Finalisation ####

###### 68.1. Stable Public Argument Structure ####

test_that("The final public interface preserves all supported arguments and defaults", {

    expected = as.pairlist(

        alist(

            data = ,

            n = NULL,

            variables = NULL,

            preserve = NULL,

            exclude = NULL,

            transform = NULL,

            types = NULL,

            methods = NULL,

            method = "auto",

            structure = "auto",

            missing = "preserve",

            constraints = NULL,

            privacy = "standard",

            epsilon = NULL,

            delta = NULL,

            seed = NULL,

            warn = TRUE,

            generate = FALSE,

            compositions = list(),

            totals = 1,

            missing_method = "independent",

            missing_predictors = NULL,

            constraint_rules = list(),

            constraint_config = list(),

            assess_utility = TRUE,

            utility_variables = NULL,

            utility_weights = NULL,

            utility_allow_partial = TRUE,

            utility_models = NULL,

            utility_analytical_config = list(),

            assess_privacy = TRUE,

            quasi_identifiers = NULL,

            sensitive = NULL,

            privacy_record_config = list(),

            privacy_identity_config = list(),

            privacy_config = list()

        )

    )

    expect_identical(

        formals(anonymise),

        expected

    )

    expect_length(

        formals(anonymise),

        36L

    )

    expect_false(

        anyDuplicated(names(formals(anonymise))) > 0L

    )

    expect_false(

        "..." %in% names(formals(anonymise))

    )

})


###### 68.2. Public Namespace Stability ####

test_that("The supported public workflow functions are exported", {

    exports = getNamespaceExports(

        "AnonymiseR"

    )

    expect_true(

        "anonymise" %in% exports

    )

    expect_true(

        "anonymised_data" %in% exports

    )

    expect_true(

        "anonymiser_report" %in% exports

    )

    expect_false(

        ".anon_execute_public_generation" %in% exports

    )

    expect_false(

        ".anon_construct_public_report" %in% exports

    )

    expect_false(

        ".anon_inspect_public_result_retention" %in% exports

    )

})


###### 68.3. Default Planning Behaviour ####

test_that("The default public interface returns a planning result", {

    result = anonymise(

        data = public_generation_test_data(),

        warn = FALSE

    )

    expect_s3_class(

        result,

        "anonymiser"

    )

    expect_identical(

        result$metadata$status,

        "planned"

    )

    expect_null(result$data)

    expect_null(

        anonymised_data(result)

    )

    expect_false(

        result$metadata$generation_performed

    )

    expect_false(

        result$metadata$utility_assessment_complete

    )

    expect_false(

        result$metadata$privacy_assessment_complete

    )

    expect_false(

        result$metadata$export_eligible

    )

})


###### 68.4. Default Automatic Assessments ####

test_that("Public generation requests statistical utility and privacy assessment by default", {

    result = anonymise(

        data = public_generation_test_data(),

        method = "independent",

        generate = TRUE,

        n = 100L,

        seed = 123,

        warn = FALSE

    )

    report = anonymiser_report(result)

    expect_true(

        result$utility$requested

    )

    expect_true(

        result$privacy$requested

    )

    expect_identical(

        report$utility$status,

        result$utility$status

    )

    expect_identical(

        report$privacy$status,

        result$privacy$status

    )

    expect_false(

        report$analytical$requested

    )

    expect_false(

        report$export_authorised

    )

})


###### 68.5. Explicit Assessment Configuration ####

test_that("Public assessment configuration remains independently controllable", {

    result = anonymise(

        data = public_generation_test_data(),

        method = "independent",

        generate = TRUE,

        n = 100L,

        seed = 123,

        assess_utility = FALSE,

        assess_privacy = TRUE,

        warn = FALSE

    )

    report = anonymiser_report(result)

    expect_true(

        report$generation$complete

    )

    expect_false(

        report$utility$performed

    )

    expect_false(

        report$utility$complete

    )

    expect_false(

        report$utility$score_available

    )

    expect_true(

        result$privacy$requested

    )

    expect_false(

        report$export_authorised

    )

})


###### 68.6. Public Argument Validation ####

test_that("The final public interface does not silently accept unsupported arguments", {

    expect_error(

        anonymise(

            data = public_generation_test_data(),

            unsupported_argument = TRUE

        ),

        regexp = "unused argument"

    )

})


###### 68.7. Public Dataset and Reporting Compatibility ####

test_that("The public interface provides compatible generation and reporting access", {

    result = anonymise(

        data = public_generation_test_data(),

        method = "independent",

        generate = TRUE,

        n = 100L,

        seed = 123,

        assess_utility = FALSE,

        assess_privacy = FALSE,

        warn = FALSE

    )

    synthetic = anonymised_data(result)

    report = anonymiser_report(result)

    result_summary = summary(result)

    expect_s3_class(

        synthetic,

        "data.frame"

    )

    expect_equal(

        nrow(synthetic),

        100L

    )

    expect_identical(

        synthetic,

        result$data

    )

    expect_identical(

        report,

        anonymiser_report(result_summary)

    )

    expect_length(

        names(result),

        10L

    )

    expect_length(

        names(result_summary),

        9L

    )

    expect_true(

        report$local_only

    )

    expect_false(

        report$export_authorised

    )

})


#### 69. End-to-End Public Integration ####

###### 69.1. Integration Test Dataset ####

public_integration_test_data = function() {

    index = seq_len(180L)

    age = 20L + as.integer(
        (index * 7L) %% 45L
    )

    employed = index %% 5L != 0L

    data.frame(

        age = age,

        income = 1500.5 +

            65 * age +

            ((index * 137L) %% 800L) / 10,

        employed = employed,

        hours = as.integer(

            ifelse(

                employed,

                20L + (index * 11L) %% 25L,

                0L

            )

        ),

        group = factor(

            rep(

                c("A", "B", "C"),

                length.out = length(index)

            )

        )

    )
}


###### 69.2. Complete Synthetic Generation Workflow ####

test_that("The complete public workflow generates and assesses mixed-type datasets", {

    data = public_integration_test_data()

    result = anonymise(

        data = data,

        method = "auto",

        generate = TRUE,

        n = 250L,

        seed = 123,

        quasi_identifiers = c("age", "group"),

        sensitive = "income",

        warn = FALSE

    )

    synthetic = anonymised_data(result)

    report = anonymiser_report(result)

    expect_s3_class(result, "anonymiser")

    expect_s3_class(synthetic, "data.frame")

    expect_equal(nrow(synthetic), 250L)

    expect_equal(ncol(synthetic), ncol(data))

    expect_identical(

        names(synthetic),

        names(data)

    )

    expect_identical(

        result$generation$status,

        "generated"

    )

    expect_true(result$metadata$generation_complete)

    expect_true(report$generation$complete)

    expect_true(result$utility$requested)

    expect_true(result$privacy$requested)

    expect_true(

        result$metadata$result_architecture$retention$valid

    )

    expect_false(

        report$selection$original_information_retained

    )

    expect_false(report$export_authorised)

    expect_false(result$metadata$export_eligible)

})


###### 69.3. Mixed-Type Output Compatibility ####

test_that("The public workflow preserves supported variable storage classes", {

    data = public_integration_test_data()

    result = anonymise(

        data = data,

        method = "independent",

        generate = TRUE,

        n = 250L,

        seed = 123,

        assess_utility = FALSE,

        assess_privacy = FALSE,

        warn = FALSE

    )

    synthetic = anonymised_data(result)

    expect_true(is.numeric(synthetic$age))

    expect_true(is.numeric(synthetic$income))

    expect_true(is.logical(synthetic$employed))

    expect_true(is.numeric(synthetic$hours))

    expect_true(is.factor(synthetic$group))

    expect_true(

        all(

            synthetic$age == round(synthetic$age),

            na.rm = TRUE

        )

    )

    expect_true(

        all(

            synthetic$hours == round(synthetic$hours),

            na.rm = TRUE

        )

    )

    expect_identical(

        levels(synthetic$group),

        levels(data$group)

    )

})


###### 69.4. Selective Anonymisation Workflow ####

test_that("Selective generation integrates synthetic and preserved variables", {

    data = public_integration_test_data()

    result = anonymise(

        data = data,

        variables = c(
            "age",
            "income",
            "employed",
            "hours"
        ),

        preserve = "group",

        method = "independent",

        generate = TRUE,

        n = nrow(data),

        seed = 123,

        assess_utility = FALSE,

        assess_privacy = FALSE,

        warn = FALSE

    )

    synthetic = anonymised_data(result)

    report = anonymiser_report(result)

    expect_equal(nrow(synthetic), nrow(data))

    expect_equal(ncol(synthetic), ncol(data))

    expect_equal(

        report$selection$synthetic_returned,

        4L

    )

    expect_equal(

        report$selection$preserved_returned,

        1L

    )

    expect_true(

        report$selection$partially_synthetic

    )

    expect_false(

        report$selection$fully_synthetic

    )

    expect_true(

        report$selection$original_information_retained

    )

    expect_true(

        all(synthetic$group %in% data$group)

    )

    expect_false(report$export_authorised)

})


###### 69.5. Combined Variable Handling Workflow ####

test_that("Synthetic generation integrates preserved, transformed and excluded variables", {

    data = public_integration_test_data()

    data$id = seq_len(nrow(data))

    result = anonymise(

        data = data,

        variables = c(
            "income",
            "employed",
            "hours"
        ),

        preserve = "group",

        exclude = "id",

        transform = list(

            age = list(

                method = "round",

                digits = -1

            )

        ),

        method = "independent",

        generate = TRUE,

        n = nrow(data),

        seed = 123,

        assess_utility = FALSE,

        assess_privacy = FALSE,

        warn = FALSE

    )

    synthetic = anonymised_data(result)

    report = anonymiser_report(result)

    expect_equal(nrow(synthetic), nrow(data))

    expect_equal(ncol(synthetic), 5L)

    expect_false("id" %in% names(synthetic))

    expect_setequal(

        names(synthetic),

        c(

            "age",

            "income",

            "employed",

            "hours",

            "group"

        )

    )

    expect_equal(

        report$selection$synthetic_returned,

        3L

    )

    expect_equal(

        report$selection$preserved_returned,

        1L

    )

    expect_equal(

        report$selection$transformed_returned,

        1L

    )

    expect_equal(

        report$selection$excluded_requested,

        1L

    )

    expect_true(

        all(

            synthetic$age %in%

                round(data$age, digits = -1)

        )

    )

    expect_true(

        report$selection$original_information_retained

    )

    expect_false(report$export_authorised)

})


###### 69.6. Integrated Missingness Workflow ####

test_that("Public synthetic generation integrates joint missingness generation", {

    data = public_integration_test_data()

    missing_rows = seq(

        from = 5L,

        to = nrow(data),

        by = 5L

    )

    data$income[missing_rows] = NA_real_

    data$hours[missing_rows] = NA_integer_

    result = anonymise(

        data = data,

        method = "independent",

        missing = "preserve",

        missing_method = "joint",

        generate = TRUE,

        n = 250L,

        seed = 123,

        assess_utility = TRUE,

        assess_privacy = FALSE,

        warn = FALSE

    )

    synthetic = anonymised_data(result)

    report = anonymiser_report(result)

    expect_s3_class(synthetic, "data.frame")

    expect_equal(nrow(synthetic), 250L)

    expect_true(anyNA(synthetic$income))

    expect_true(anyNA(synthetic$hours))

    expect_true(

        any(!is.na(synthetic$income))

    )

    expect_true(

        any(!is.na(synthetic$hours))

    )

    expect_true(report$generation$complete)

    expect_true(result$utility$requested)

    expect_false(report$privacy$performed)

    expect_false(report$export_authorised)

})


###### 69.7. Integrated Structural Constraint Workflow ####

test_that("The public workflow enforces variable-specific and conditional structural constraints", {

    data = public_integration_test_data()

    result = anonymise(

        data = data,

        method = "independent",

        generate = TRUE,

        n = 250L,

        constraints = list(

            hours = list(

                min = 0,

                max = 60,

                integer = TRUE

            )

        ),

        constraint_rules = list(

            unemployment_hours = list(

                type = "conditional",

                when = "employed",

                equals = FALSE,

                target = "hours",

                value = 0L,

                repair = TRUE

            )

        ),

        constraint_config = list(

            max_batches = 15L,

            batch_factor = 2,

            on_failure = "error"

        ),

        seed = 123,

        assess_utility = TRUE,

        assess_privacy = FALSE,

        warn = FALSE

    )

    synthetic = anonymised_data(result)

    report = anonymiser_report(result)

    expect_s3_class(synthetic, "data.frame")

    expect_equal(nrow(synthetic), 250L)

    expect_true(

        all(synthetic$hours >= 0)

    )

    expect_true(

        all(synthetic$hours <= 60)

    )

    expect_true(

        all(

            synthetic$hours ==

                round(synthetic$hours)

        )

    )

    expect_true(

        any(!synthetic$employed)

    )

    expect_true(

        all(

            synthetic$hours[
                !synthetic$employed
            ] == 0

        )

    )

    expect_true(report$generation$complete)

    expect_true(report$constraints$performed)

    expect_true(

        report$constraints$final_structure_validated

    )

    expect_false(report$export_authorised)

})


###### 69.8. Compositional Generation Workflow ####

test_that("The public workflow generates valid compositional datasets", {

    index = seq_len(180L)

    housing = 0.30 +

        ((index * 7L) %% 20L) / 100

    food = 0.20 +

        ((index * 11L) %% 10L) / 100

    transport = 0.10 +

        ((index * 13L) %% 10L) / 100

    data = data.frame(

        housing = housing,

        food = food,

        transport = transport,

        other = 1 - housing - food - transport

    )

    result = anonymise(

        data = data,

        method = "independent",

        generate = TRUE,

        n = 250L,

        compositions = list(

            expenditure = c(

                "housing",

                "food",

                "transport",

                "other"

            )

        ),

        totals = 1,

        constraint_rules = list(

            expenditure_total = list(

                type = "sum",

                components = c(

                    "housing",

                    "food",

                    "transport",

                    "other"

                ),

                total = 1,

                tolerance = 1e-8

            )

        ),

        seed = 123,

        assess_utility = TRUE,

        assess_privacy = TRUE,

        warn = FALSE

    )

    synthetic = anonymised_data(result)

    report = anonymiser_report(result)

    expect_s3_class(synthetic, "data.frame")

    expect_equal(nrow(synthetic), 250L)

    expect_equal(ncol(synthetic), 4L)

    expect_false(anyNA(synthetic))

    expect_true(

        all(as.matrix(synthetic) >= 0)

    )

    expect_true(

        all(as.matrix(synthetic) <= 1)

    )

    expect_equal(

        rowSums(synthetic),

        rep(1, 250L),

        tolerance = 1e-8

    )

    expect_true(report$generation$complete)

    expect_true(

        report$constraints$final_structure_validated

    )

    expect_false(report$export_authorised)

})


###### 69.9. Integrated Statistical Utility Assessment ####

test_that("Statistical utility assessment is connected to the returned synthetic dataset", {

    data = public_integration_test_data()

    result = anonymise(

        data = data,

        method = "independent",

        generate = TRUE,

        n = 250L,

        assess_utility = TRUE,

        utility_variables = c(

            "age",

            "income"

        ),

        utility_allow_partial = TRUE,

        assess_privacy = FALSE,

        seed = 123,

        warn = FALSE

    )

    report = anonymiser_report(result)

    expect_true(result$utility$requested)

    expect_true(report$utility$performed)

    expect_identical(

        report$utility$status,

        result$utility$status

    )

    expect_identical(

        report$utility$complete,

        isTRUE(

            result$metadata$utility_assessment_complete

        )

    )

    expect_identical(

        report$utility$score_available,

        isTRUE(

            result$metadata$utility_score_available

        )

    )

    if (report$utility$score_available) {

        expect_true(

            is.finite(report$utility$score)

        )

    }

    expect_false(

        report$utility$disclosure_protection_established

    )

    expect_false(report$export_authorised)

})


###### 69.10. Integrated Analytical Utility Assessment ####

test_that("Public generation integrates optional EconR analytical utility assessment", {

    data = public_integration_test_data()

    result = anonymise(

        data = data,

        method = "independent",

        generate = TRUE,

        n = 250L,

        assess_utility = TRUE,

        utility_models = list(

            income_lm = list(

                formula = income ~ age,

                model = "lm"

            )

        ),

        assess_privacy = FALSE,

        seed = 123,

        warn = FALSE

    )

    report = anonymiser_report(result)

    expect_true(report$generation$complete)

    expect_true(report$analytical$requested)

    expect_equal(

        report$analytical$models_requested,

        1L

    )

    expect_identical(

        report$analytical$backend,

        "EconR"

    )

    if (

        isTRUE(

            result$utility$analytical$backend_available

        )

    ) {

        expect_true(report$analytical$performed)

        expect_equal(

            report$analytical$models_compared,

            1L

        )

    } else {

        expect_false(report$analytical$complete)

        expect_equal(

            report$analytical$models_compared,

            0L

        )

    }

    expect_true(

        result$metadata$result_architecture$retention$valid

    )

    expect_null(result$generation$models)

    expect_false(

        report$analytical$disclosure_protection_established

    )

    expect_false(report$export_authorised)

})


###### 69.11. Integrated Disclosure-Risk Assessment ####

test_that("Public generation integrates disclosure diagnostics without authorising release", {

    data = public_integration_test_data()

    result = anonymise(

        data = data,

        method = "independent",

        generate = TRUE,

        n = 250L,

        assess_utility = TRUE,

        assess_privacy = TRUE,

        quasi_identifiers = c(

            "age",

            "group"

        ),

        sensitive = "income",

        seed = 123,

        warn = FALSE

    )

    report = anonymiser_report(result)

    expect_true(result$privacy$requested)

    expect_true(report$privacy$performed)

    expect_identical(

        report$privacy$status,

        result$privacy$status

    )

    expect_identical(

        report$privacy$risk_level,

        result$metadata$privacy_risk_level

    )

    expect_identical(

        report$privacy$release_status,

        result$metadata$release_status

    )

    expect_identical(

        report$privacy$complete,

        isTRUE(

            result$metadata$privacy_assessment_complete

        )

    )

    expect_equal(

        report$warnings$total,

        length(result$warnings)

    )

    expect_false(

        report$privacy$formal_privacy_guarantee

    )

    expect_false(report$privacy$export_authorised)

    expect_false(result$metadata$export_eligible)

})


###### 69.12. Incomplete Generation and Assessment ####

test_that("Incomplete generation cannot be represented as a complete synthetic workflow", {

    data = data.frame(

        id = seq_len(180L),

        income = public_integration_test_data()$income

    )

    result = anonymise(

        data = data,

        method = "independent",

        generate = TRUE,

        n = 250L,

        assess_utility = TRUE,

        utility_allow_partial = TRUE,

        assess_privacy = TRUE,

        seed = 123,

        warn = FALSE

    )

    report = anonymiser_report(result)

    expect_s3_class(result, "anonymiser")

    expect_false(

        "id" %in% names(result$data)

    )

    expect_false(report$generation$complete)

    expect_false(result$metadata$generation_complete)

    expect_false(

        result$metadata$result_architecture$
            generation_complete

    )

    expect_false(report$export_authorised)

    expect_false(result$metadata$export_eligible)

})


###### 69.13. Preserved Identifier Disclosure Diagnostics ####

test_that("Preserved identifiers remain subject to disclosure restrictions", {

    data = public_integration_test_data()

    data$id = seq_len(nrow(data))

    result = anonymise(

        data = data,

        preserve = "id",

        generate = FALSE,

        warn = FALSE

    )

    report = anonymiser_report(result)

    expect_true(

        "id" %in% result$selection$preserve

    )

    expect_true(

        "ANON-P105" %in%

            result$privacy$table$code

    )

    expect_true(report$warnings$total > 0L)

    expect_false(report$generation$data_available)

    expect_false(report$privacy$complete)

    expect_false(report$export_authorised)

    expect_false(result$metadata$export_eligible)

})


###### 69.14. Disabled Assessment Workflow ####

test_that("Disabled assessments preserve generation results without implying privacy protection", {

    data = public_integration_test_data()

    result = anonymise(

        data = data,

        method = "independent",

        generate = TRUE,

        n = 250L,

        assess_utility = FALSE,

        assess_privacy = FALSE,

        seed = 123,

        warn = FALSE

    )

    report = anonymiser_report(result)

    expect_true(report$generation$complete)

    expect_equal(

        nrow(anonymised_data(result)),

        250L

    )

    expect_false(report$utility$performed)

    expect_false(report$utility$complete)

    expect_false(report$utility$score_available)

    expect_false(report$analytical$performed)

    expect_false(report$privacy$performed)

    expect_false(report$privacy$complete)

    expect_false(report$export_authorised)

})


###### 69.15. End-to-End Result Architecture ####

test_that("The complete public workflow produces consistent result and summary architectures", {

    data = public_integration_test_data()

    result = anonymise(

        data = data,

        method = "independent",

        generate = TRUE,

        n = 250L,

        seed = 123,

        assess_utility = TRUE,

        assess_privacy = TRUE,

        warn = FALSE

    )

    result_summary = summary(result)

    report = anonymiser_report(result)

    architecture = result$metadata$result_architecture

    expect_s3_class(result, "anonymiser")

    expect_s3_class(

        result_summary,

        "summary.anonymiser"

    )

    expect_length(names(result), 10L)

    expect_length(names(result_summary), 9L)

    expect_identical(

        names(result),

        AnonymiseR:::.anon_public_result_components()

    )

    expect_identical(

        report,

        anonymiser_report(result_summary)

    )

    expect_identical(

        architecture$returned_variables,

        names(anonymised_data(result))

    )

    expect_equal(

        architecture$n_returned,

        nrow(anonymised_data(result))

    )

    expect_equal(

        architecture$p_returned,

        ncol(anonymised_data(result))

    )

    expect_true(architecture$retention$valid)

    expect_true(architecture$diagnostics_local_only)

    expect_false(architecture$complete_object_shareable)

    expect_false(architecture$export_authorised)

})


###### 69.16. Integrated Printing and Summary Workflow ####

test_that("Generated datasets support integrated printing and summary reporting", {

    result = anonymise(

        data = public_integration_test_data(),

        method = "independent",

        generate = TRUE,

        n = 250L,

        seed = 123,

        assess_utility = FALSE,

        assess_privacy = FALSE,

        warn = FALSE

    )

    result_summary = summary(result)

    result_output = capture.output(

        print(result)

    )

    summary_output = capture.output(

        print(

            result_summary,

            details = TRUE,

            max_warnings = 5L

        )

    )

    expect_true(

        any(

            grepl(

                "Integrated Assessment",

                result_output,

                fixed = TRUE

            )

        )

    )

    expect_true(

        any(

            grepl(

                "Returned Variables",

                summary_output,

                fixed = TRUE

            )

        )

    )

    expect_true(

        any(

            grepl(

                "External disclosure is not authorised.",

                result_output,

                fixed = TRUE

            )

        )

    )

    expect_true(

        any(

            grepl(

                "External disclosure is not authorised.",

                summary_output,

                fixed = TRUE

            )

        )

    )

})


###### 69.17. Original Dataset Preservation ####

test_that("The complete synthetic generation workflow does not modify the original dataset", {

    data = public_integration_test_data()

    original = serialize(

        data,

        connection = NULL

    )

    result = anonymise(

        data = data,

        method = "independent",

        generate = TRUE,

        n = 250L,

        seed = 123,

        assess_utility = TRUE,

        assess_privacy = TRUE,

        warn = FALSE

    )

    expect_identical(

        serialize(

            data,

            connection = NULL

        ),

        original

    )

    expect_true(

        result$metadata$result_architecture$
            retention$source_copy_checked

    )

    expect_true(

        result$metadata$result_architecture$
            retention$valid

    )

    expect_null(result$generation$models)

})


###### 69.18. End-to-End Reproducibility ####

test_that("Identical public generation configurations produce reproducible synthetic datasets", {

    data = public_integration_test_data()

    result_first = anonymise(

        data = data,

        method = "independent",

        generate = TRUE,

        n = 250L,

        seed = 123,

        assess_utility = TRUE,

        assess_privacy = FALSE,

        warn = FALSE

    )

    result_second = anonymise(

        data = data,

        method = "independent",

        generate = TRUE,

        n = 250L,

        seed = 123,

        assess_utility = TRUE,

        assess_privacy = FALSE,

        warn = FALSE

    )

    expect_identical(

        anonymised_data(result_first),

        anonymised_data(result_second)

    )

    expect_identical(

        result_first$generation$status,

        result_second$generation$status

    )

    expect_identical(

        anonymiser_report(result_first),

        anonymiser_report(result_second)

    )

    expect_true(

        result_first$metadata$result_architecture$
            reproducibility_available

    )

    expect_true(

        result_second$metadata$result_architecture$
            reproducibility_available

    )

})


###### 69.19. Random Number Generator Preservation ####

test_that("Seeded end-to-end generation preserves the external random number generator state", {

    data = public_integration_test_data()

    set.seed(2027)

    original_seed = .Random.seed

    original_kind = RNGkind()

    result = anonymise(

        data = data,

        method = "independent",

        generate = TRUE,

        n = 250L,

        seed = 123,

        assess_utility = TRUE,

        assess_privacy = TRUE,

        warn = FALSE

    )

    expect_identical(

        .Random.seed,

        original_seed

    )

    expect_identical(

        RNGkind(),

        original_kind

    )

    expect_true(

        result$metadata$result_architecture$
            reproducibility_available

    )

})


###### 69.20. End-to-End Serialisation ####

test_that("Complete public results remain usable after serialisation and restoration", {

    result = anonymise(

        data = public_integration_test_data(),

        method = "independent",

        generate = TRUE,

        n = 250L,

        seed = 123,

        assess_utility = TRUE,

        assess_privacy = TRUE,

        warn = FALSE

    )

    restored = unserialize(

        serialize(

            result,

            connection = NULL

        )

    )

    expect_s3_class(restored, "anonymiser")

    expect_identical(restored, result)

    expect_identical(

        anonymised_data(restored),

        anonymised_data(result)

    )

    expect_identical(

        anonymiser_report(restored),

        anonymiser_report(result)

    )

    expect_true(

        restored$metadata$result_architecture$
            retention$valid

    )

    expect_false(

        restored$metadata$result_architecture$
            export_authorised

    )

})