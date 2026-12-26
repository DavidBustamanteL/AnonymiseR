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
            "totals"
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


test_that("Unimplemented constraints produce errors", {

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


#### 44. Public Synthetic Generation ####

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


###### 44.2. Generation Strategy Resolution ####

test_that("Public generation strategies resolve correctly", {

    expect_identical(
        .anon_resolve_generation_method("auto"),
        "conditional"
    )

    expect_identical(
        .anon_resolve_generation_method("independent"),
        "independent"
    )

    expect_identical(
        .anon_resolve_generation_method("conditional"),
        "conditional"
    )

    expect_identical(
        .anon_resolve_generation_method("copula"),
        "copula"
    )

    expect_error(
        .anon_resolve_generation_method("invalid"),
        "ANON-G013"
    )

})


###### 44.3. Planning Compatibility ####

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


###### 44.4. Independent Public Generation ####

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


###### 44.5. Automatic Public Generation ####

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


###### 44.6. Generation Reproducibility ####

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


###### 44.7. Random Number Generator Preservation ####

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


###### 44.8. Original Data Preservation ####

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


###### 44.9. Dataset Assembly ####

test_that("Generated datasets retain requested column ordering", {

    data = data.frame(
        y = 1:5,
        x = 6:10
    )

    synthetic = .anon_assemble_generated_dataset(
        data = data,
        requested = c("x", "y"),
        n = 5
    )

    expect_identical(
        names(synthetic),
        c("x", "y")
    )

    expect_equal(
        nrow(synthetic),
        5
    )

    expect_identical(
        synthetic$x,
        data$x
    )

})


###### 44.10. Invalid Synthetic Datasets ####

test_that("Invalid generated dataset structures are rejected", {

    expect_false(
        .anon_validate_generated_dataset(
            data = NULL,
            requested = "x",
            n = 10
        )
    )

    expect_false(
        .anon_validate_generated_dataset(
            data = data.frame(y = 1:10),
            requested = "x",
            n = 10
        )
    )

    expect_false(
        .anon_validate_generated_dataset(
            data = data.frame(x = 1:20),
            requested = "x",
            n = 10
        )
    )

    expect_false(
        .anon_validate_generated_dataset(
            data = data.frame(x = numeric(0)),
            requested = "x",
            n = 10
        )
    )

})


###### 44.11. Partial Generation ####

test_that("Incomplete generation is not reported as successful", {

    expect_identical(

        .anon_public_generation_status(
            data = data.frame(x = 1:10),
            requested = c("x", "y"),
            n = 10,
            engine_status = "generated"
        ),

        "partially_generated"
    )

    expect_identical(

        .anon_public_generation_status(
            data = data.frame(x = 1:5),
            requested = "x",
            n = 10,
            engine_status = "generated"
        ),

        "partially_generated"
    )

})


###### 44.12. Generation Failure ####

test_that("Generation failures are explicitly recorded", {

    generator = function() {

        stop("Test generation failure.")

    }

    result = .anon_execute_generation_engine(
        engine = generator,
        arguments = list()
    )

    expect_identical(
        result$status,
        "failed"
    )

    expect_null(
        result$data
    )

    expect_true(
        is.character(result$error_class)
    )

})


###### 44.13. Unavailable Integrations ####

test_that("Unimplemented execution options are not silently ignored", {

    data = public_generation_test_data()

    expect_error(

        anonymise(
            data = data,
            preserve = "gender",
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


###### 44.14. Generation Privacy Safeguards ####

test_that("Public generation does not authorise external release", {

    result = anonymise(
        data = public_generation_test_data(),
        method = "independent",
        generate = TRUE,
        n = 100,
        seed = 123,
        warn = FALSE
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


###### 44.15. Compositional Generation ####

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

#### 45. Public Generation Execution Integrity ####

###### 45.1. Complete Generated Output ####

test_that(
    "Complete generated output passes integrity assessment",
    {

        dat = data.frame(
            age = 1:10,
            income = seq(1000, 10000, by = 1000)
        )

        result = .anon_assess_generation_integrity(

            data = dat,

            requested = c("age", "income"),

            n = 10

        )

        expect_true(result$available)

        expect_true(result$valid)

        expect_true(result$complete)

        expect_true(result$valid_structure)

        expect_true(result$valid_sample_size)

        expect_true(result$valid_variables)

        expect_identical(result$n_requested, 10L)

        expect_identical(result$n_generated, 10L)

        expect_length(result$omitted, 0L)

        expect_length(result$unexpected, 0L)

    }
)


###### 45.2. Incomplete Generated Output ####

test_that(
    "Missing generated variables are identified",
    {

        dat = data.frame(age = 1:10)

        result = .anon_assess_generation_integrity(

            data = dat,

            requested = c("age", "income"),

            n = 10

        )

        expect_true(result$available)

        expect_true(result$valid)

        expect_false(result$complete)

        expect_identical(
            result$omitted,
            "income"
        )

        expect_identical(
            result$generated,
            "age"
        )

    }
)


###### 45.3. Incorrect Generated Sample Size ####

test_that(
    "Incorrect generated sample sizes fail integrity assessment",
    {

        result = .anon_assess_generation_integrity(

            data = data.frame(age = 1:5),

            requested = "age",

            n = 10

        )

        expect_true(result$available)

        expect_false(result$valid)

        expect_false(result$complete)

        expect_false(result$valid_sample_size)

        expect_identical(result$n_generated, 5L)

        expect_identical(result$n_requested, 10L)

    }
)


###### 45.4. Unexpected Generated Variables ####

test_that(
    "Unexpected generated variables invalidate output",
    {

        dat = data.frame(

            age = 1:10,

            id = 101:110

        )

        result = .anon_assess_generation_integrity(

            data = dat,

            requested = "age",

            n = 10

        )

        expect_false(result$valid)

        expect_false(result$complete)

        expect_false(result$valid_variables)

        expect_identical(
            result$unexpected,
            "id"
        )

    }
)


###### 45.5. Duplicated Generated Variable Names ####

test_that(
    "Duplicated generated variable names invalidate output",
    {

        dat = data.frame(

            age = 1:10,

            income = 11:20

        )

        names(dat) = c("age", "age")

        result = .anon_assess_generation_integrity(

            data = dat,

            requested = "age",

            n = 10

        )

        expect_true(result$duplicate_names)

        expect_false(result$valid)

        expect_false(result$complete)

    }
)


###### 45.6. Unavailable and Invalid Output ####

test_that(
    "Unavailable and invalid generation results are distinguished",
    {

        unavailable = .anon_assess_generation_integrity(

            data = NULL,

            requested = "age",

            n = 10

        )

        invalid = .anon_assess_generation_integrity(

            data = 1:10,

            requested = "age",

            n = 10

        )

        expect_false(unavailable$available)

        expect_false(unavailable$valid)

        expect_true(invalid$available)

        expect_false(invalid$valid_structure)

        expect_false(invalid$valid)

    }
)


###### 45.7. Execution Status Resolution ####

test_that(
    "Execution statuses distinguish complete partial and failed generation",
    {

        complete = .anon_assess_generation_integrity(

            data = data.frame(age = 1:10),

            requested = "age",

            n = 10

        )

        partial = .anon_assess_generation_integrity(

            data = data.frame(age = 1:10),

            requested = c("age", "income"),

            n = 10

        )

        unavailable = .anon_assess_generation_integrity(

            data = NULL,

            requested = "age",

            n = 10

        )

        invalid = .anon_assess_generation_integrity(

            data = data.frame(age = 1:5),

            requested = "age",

            n = 10

        )

        expect_identical(

            .anon_resolve_execution_status(
                "generated",
                "generated",
                complete
            ),

            "generated"

        )

        expect_identical(

            .anon_resolve_execution_status(
                "generated",
                "generated",
                partial
            ),

            "partially_generated"

        )

        expect_identical(

            .anon_resolve_execution_status(
                "not_generated",
                "not_generated",
                unavailable
            ),

            "unavailable"

        )

        expect_identical(

            .anon_resolve_execution_status(
                "generated",
                "generated",
                invalid
            ),

            "failed"

        )

        expect_identical(

            .anon_resolve_execution_status(
                "failed",
                "failed",
                complete
            ),

            "failed"

        )

        expect_identical(

            .anon_resolve_execution_status(
                "generated",
                "generated",
                unavailable
            ),

            "failed"

        )

        expect_identical(

            .anon_resolve_execution_status(
                "partially_generated",
                "partially_generated",
                complete
            ),

            "partially_generated"

        )

    }
)


###### 45.8. Generation Finalisation ####

test_that(
    "Public generation finalisation reconciles execution metadata",
    {

        generation = list(

            status = "generated",

            performed = TRUE,

            requested_method = "auto",

            actual_method = "conditional",

            diagnostics = list(
                engine_status = "generated"
            )

        )

        result = .anon_finalise_public_generation(

            data = data.frame(

                income = 11:20,

                age = 1:10

            ),

            generation = generation,

            requested = c("age", "income"),

            n = 10

        )

        execution = result$generation$diagnostics$execution

        expect_identical(

            names(result$data),

            c("age", "income")

        )

        expect_identical(

            result$generation$status,

            "generated"

        )

        expect_true(result$generation$performed)

        expect_identical(

            result$generation$n_generated,

            10L

        )

        expect_identical(

            execution$status,

            "generated"

        )

        expect_identical(

            execution$requested_method,

            "auto"

        )

        expect_identical(

            execution$executed_method,

            "conditional"

        )

        expect_equal(

            execution$variable_coverage,

            1

        )

        expect_true(execution$output_complete)

        expect_false(execution$output_discarded)

    }
)


###### 45.9. Partial Generation Finalisation ####

test_that(
    "Incomplete output cannot be reported as complete generation",
    {

        generation = list(

            status = "generated",

            performed = TRUE,

            requested_method = "independent",

            actual_method = "independent",

            diagnostics = list(
                engine_status = "generated"
            )

        )

        result = .anon_finalise_public_generation(

            data = data.frame(age = 1:10),

            generation = generation,

            requested = c("age", "income"),

            n = 10

        )

        execution = result$generation$diagnostics$execution

        expect_identical(

            result$generation$status,

            "partially_generated"

        )

        expect_true(result$generation$performed)

        expect_true(execution$output_valid)

        expect_false(execution$output_complete)

        expect_equal(

            execution$variable_coverage,

            0.5

        )

        expect_identical(

            result$generation$diagnostics$omitted,

            "income"

        )

    }
)


###### 45.10. Invalid Output Rejection ####

test_that(
    "Invalid generated datasets are discarded",
    {

        generation = list(

            status = "generated",

            performed = TRUE,

            requested_method = "independent",

            actual_method = "independent",

            diagnostics = list(
                engine_status = "generated"
            )

        )

        result = .anon_finalise_public_generation(

            data = data.frame(age = 1:5),

            generation = generation,

            requested = "age",

            n = 10

        )

        execution = result$generation$diagnostics$execution

        expect_null(result$data)

        expect_identical(

            result$generation$status,

            "failed"

        )

        expect_false(
            result$generation$performed
        )

        expect_identical(

            result$generation$n_generated,

            0L

        )

        expect_true(execution$output_discarded)

        expect_false(execution$output_valid)

        expect_false(execution$output_complete)

        expect_null(execution$executed_method)

        expect_identical(

            execution$attempted_method,

            "independent"

        )

        expect_equal(

            execution$variable_coverage,

            0

        )

    }
)


###### 45.11. Public Generation Integration ####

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


###### 45.12. Potential Identifier Generation Protection ####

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